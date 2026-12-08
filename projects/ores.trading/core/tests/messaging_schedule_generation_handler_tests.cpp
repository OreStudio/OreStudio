/* -*- mode: c++; tab-width: 4; indent-tabs-mode: nil; c-basic-offset: 4 -*-
 *
 * Copyright (C) 2026 Marco Craveiro <marco.craveiro@gmail.com>
 *
 * This program is free software; you can redistribute it and/or modify it under
 * the terms of the GNU General Public License as published by the Free Software
 * Foundation; either version 3 of the License, or (at your option) any later
 * version.
 *
 * This program is distributed in the hope that it will be useful, but WITHOUT
 * ANY WARRANTY; without even the implied warranty of MERCHANTABILITY or FITNESS
 * FOR A PARTICULAR PURPOSE. See the GNU General Public License for more
 * details.
 *
 * You should have received a copy of the GNU General Public License along with
 * this program; if not, write to the Free Software Foundation, Inc., 51
 * Franklin Street, Fifth Floor, Boston, MA 02110-1301, USA.
 *
 */
#include "ores.nats/domain/headers.hpp"
#include "ores.nats/domain/message.hpp"
#include "ores.nats/domain/wire_codec.hpp"
#include "ores.nats/service/client.hpp"
#include "ores.refdata.api/messaging/business_day_protocol.hpp"
#include "ores.security/jwt/jwt_claims.hpp"
#include "ores.testing/database_helper.hpp"
#include "ores.testing/handler_test_support.hpp"
#include "ores.testing/make_generation_context.hpp"
#include "ores.testing/nats_options_helper.hpp"
#include "ores.trading.api/generators/swap_leg_generator.hpp"
#include "ores.trading.api/messaging/schedule_generation_protocol.hpp"
#include "ores.trading.core/messaging/schedule_generation_handler.hpp"
#include "ores.trading.core/repository/instrument_schedule_repository.hpp"
#include "ores.trading.core/repository/parent_scoped_queries.hpp"
#include "ores.trading.core/repository/swap_leg_repository.hpp"
#include "ores.trading.core/service/bus_business_days.hpp"
#include "trade_parent_seed.hpp"
#include <boost/uuid/random_generator.hpp>
#include <boost/uuid/uuid_io.hpp>
#include <atomic>
#include <catch2/catch_test_macros.hpp>
#include <chrono>
#include <cstdint>
#include <optional>
#include <string>
#include <vector>

namespace {

using ores::trading::messaging::generate_schedules_request;
using ores::trading::messaging::generate_schedules_response;
using namespace std::chrono;

const std::string
    schedule_generation_handler_subjects("ores.test.trading.schedule_generation_handler.");

/// The trading handler and a stand-in for refdata, both on the bus.
/// A port that knows no index: the legs of these tests do not float.
struct schedule_generation_handler_indexes final : ores::trading::service::index_convention_port {
    [[nodiscard]] std::vector<answer> of(std::span<const std::string> addresses,
                                         std::string_view) const override {
        return std::vector<answer>(addresses.size(),
                                   std::unexpected{std::string{"no index is known"}});
    }
};

struct schedule_generation_handler_fixture final {
    ores::testing::database_helper h;
    ores::nats::service::client nats;
    ores::testing::handler_test_keys keys;
    ores::trading::service::bus_business_days calendars;
    schedule_generation_handler_indexes indexes;
    std::vector<ores::nats::service::subscription> subs;
    boost::uuids::uuid activity_id = ores::trading::tests::write_parent_activity(h);
    boost::uuids::uuid trade_id = ores::trading::tests::write_parent_trade(h);
    boost::uuids::uuid party_id = boost::uuids::random_generator()();
    std::atomic<int> calendar_requests{0};
    std::string calendars_asked_with;
    std::string sent_with;
    std::atomic<bool> refdata_refuses{false};

    schedule_generation_handler_fixture()
        : nats(ores::testing::make_nats_options())
        , calendars(nats, schedule_generation_handler_subjects + "get_business_days") {
        nats.connect();
        REQUIRE(nats.is_connected());
        subs.push_back(
            nats.queue_subscribe(schedule_generation_handler_subjects + "get_business_days",
                                 "ores.test",
                                 [this](ores::nats::message m) { answer_calendars(m); }));
        subs.push_back(nats.queue_subscribe(
            schedule_generation_handler_subjects + "generate_schedules",
            "ores.test",
            [this](ores::nats::message m) {
                ores::trading::messaging::schedule_generation_handler(
                    nats, calendars, indexes, h.context(), std::optional(keys.verifier()))
                    .generate_schedules(std::move(m));
            }));
    }

    /// Answers every expression with a calendar that closes at weekends, over
    /// the year 2026 to 2029.
    void answer_calendars(const ores::nats::message& m) {
        using namespace ores::refdata::messaging;
        ++calendar_requests;
        const auto& codec = ores::nats::default_wire_codec();
        if (refdata_refuses) {
            nats.publish(m.reply_subject,
                         codec.encode(get_business_days_response{}),
                         {{std::string(ores::nats::headers::x_error), "forbidden"}});
            return;
        }
        const auto delegated =
            m.headers.find(std::string(ores::nats::headers::delegated_authorization));
        if (delegated != m.headers.end())
            calendars_asked_with = delegated->second;

        const auto request = codec.decode<get_business_days_request>(m.data);
        const sys_days first{year{2026} / January / 1};
        const sys_days last{year{2029} / December / 31};
        const auto day_count = static_cast<std::size_t>((last - first).count()) + 1;
        std::vector<std::uint64_t> words((day_count + 63) / 64, 0);
        for (std::size_t bit = 0; bit < day_count; ++bit) {
            const weekday week_day{first + days{static_cast<std::int64_t>(bit)}};
            if (week_day != Saturday && week_day != Sunday)
                words[bit / 64] |= std::uint64_t{1} << (bit % 64);
        }
        get_business_days_response response;
        response.success = true;
        for (const auto& expression : request->expressions)
            response.calendars.push_back({.expression = expression,
                                          .resolved = true,
                                          .horizon_first = year_month_day{first},
                                          .horizon_last = year_month_day{last},
                                          .words = words});
        nats.publish(m.reply_subject, codec.encode(response));
    }

    /// A token of the test tenant that names an account, with @p permissions.
    [[nodiscard]] std::string token(const std::vector<std::string>& permissions) {
        auto claims = ores::security::jwt::jwt_claims::with_ttl(minutes(5));
        claims.subject = "handler-test";
        claims.username = h.db_user();
        claims.issuer = keys.issuer;
        claims.audience = keys.audience;
        claims.tenant_id = h.tenant_id().to_string();
        claims.party_id = boost::uuids::to_string(party_id);
        claims.visible_party_ids = {boost::uuids::to_string(party_id)};
        claims.roles = permissions;
        return *keys.verifier().create_token(claims);
    }

    void state_schedule() {
        ores::trading::domain::instrument_schedule row;
        row.tenant_id = h.tenant_id();
        row.modified_by = h.db_user();
        row.performed_by = h.db_user();
        row.change_reason_code = "system.test";
        row.change_commentary = "Schedule generation handler test";
        row.trade_id = trade_id;
        row.trade_activity_id = activity_id;
        row.owner_role = "swap";
        row.owner_number = 1;
        row.schedule_role = "schedule";
        row.sequence_number = 1;
        row.schedule_kind = "rules";
        row.start_date = year{2026} / February / 14;
        row.end_date = year{2026} / November / 14;
        row.tenor = "3M";
        row.calendar = "TARGET";
        row.convention = "F";
        const auto as_party =
            h.context().with_party(h.tenant_id(), party_id, {party_id}, h.db_user());
        ores::trading::repository::instrument_schedule_repository().write(as_party, row);

        auto gen = ores::testing::make_generation_context(h);
        auto leg = ores::trading::generators::generate_synthetic_swap_leg(gen);
        leg.identity.trade_id = row.trade_id;
        leg.identity.leg_number = row.owner_number;
        leg.identity.trade_activity_id = row.trade_activity_id;
        leg.identity.party_id = party_id;
        leg.floating_index_code.clear();
        ores::trading::repository::swap_leg_repository().write(as_party, leg);
    }

    [[nodiscard]] ores::nats::message send(const generate_schedules_request& request,
                                           const std::vector<std::string>& permissions) {
        sent_with = token(permissions);
        return ores::testing::request(
            nats, schedule_generation_handler_subjects + "generate_schedules", sent_with, request);
    }

    [[nodiscard]] auto stored_dates() {
        return ores::trading::repository::read_generated_schedule_dates_by_trade_ids(
            h.context(), {boost::uuids::to_string(trade_id)});
    }
};

const std::vector<std::string> schedule_generation_write{"trading::generated_schedules:write"};

} // namespace

TEST_CASE("generate_schedules_stores_dates_with_calendars_read_over_the_bus", "[messaging]") {
    schedule_generation_handler_fixture f;
    f.state_schedule();

    const auto reply = ores::testing::decode_reply<generate_schedules_response>(
        f.send({.trade_ids = {f.trade_id}}, schedule_generation_write));

    REQUIRE(reply);
    CHECK(reply->success);
    CHECK(reply->refusals.empty());
    CHECK(reply->schedules_written == 1);
    CHECK(reply->dates_written == 4);
    CHECK(f.calendar_requests == 1);
    CHECK(f.calendars_asked_with == "Bearer " + f.sent_with);
    const auto dates = f.stored_dates();
    REQUIRE(dates.size() == 4);
    CHECK(dates.front().schedule_date == year{2026} / February / 16);
    CHECK(dates.back().schedule_date == year{2026} / November / 16);
}

TEST_CASE("generate_schedules_names_the_leg_when_refdata_refuses_the_calendars", "[messaging]") {
    schedule_generation_handler_fixture f;
    f.state_schedule();
    f.refdata_refuses = true;

    const auto reply = ores::testing::decode_reply<generate_schedules_response>(
        f.send({.trade_ids = {f.trade_id}}, schedule_generation_write));

    REQUIRE(reply);
    CHECK(reply->success);
    CHECK(reply->schedules_written == 0);
    REQUIRE(reply->refusals.size() == 1);
    CHECK(reply->refusals[0].trade_id == f.trade_id);
    CHECK(reply->refusals[0].owner_number == 1);
    CHECK(reply->refusals[0].reason.find("refused") != std::string::npos);
    CHECK(f.stored_dates().empty());
}

TEST_CASE("generate_schedules_is_forbidden_without_the_write_permission", "[messaging]") {
    schedule_generation_handler_fixture f;
    f.state_schedule();

    const auto reply = f.send({.trade_ids = {f.trade_id}}, {"trading::generated_schedules:read"});

    CHECK_FALSE(ores::testing::error_of(reply).empty());
    CHECK(f.calendar_requests == 0);
    CHECK(f.stored_dates().empty());
}

TEST_CASE("generate_schedules_refuses_a_request_past_its_cap", "[messaging]") {
    schedule_generation_handler_fixture f;
    generate_schedules_request request;
    request.trade_ids.assign(ores::trading::messaging::max_schedule_generation_trades + 1,
                             f.trade_id);

    const auto reply = ores::testing::decode_reply<generate_schedules_response>(
        f.send(request, schedule_generation_write));

    REQUIRE(reply);
    CHECK_FALSE(reply->success);
    CHECK(reply->message.find("1000") != std::string::npos);
    CHECK(f.calendar_requests == 0);
}
