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
#include "ores.logging/logger.hpp"
#include "ores.marketdata.api/generators/market_series_generator.hpp"
#include "ores.marketdata.api/messaging/operations_protocol.hpp"
#include "ores.marketdata.core/messaging/manual_fixing_handler.hpp"
#include "ores.marketdata.core/repository/fixing_read_repository.hpp"
#include "ores.marketdata.core/repository/market_series_repository.hpp"
#include "ores.nats/service/nats_client.hpp"
#include "ores.security/jwt/jwt_authenticator.hpp"
#include "ores.testing/make_generation_context.hpp"
#include "ores.testing/nats_options_helper.hpp"
#include "ores.testing/scoped_database_helper.hpp"
#include "test_suite.hpp"
#include "tick_handler_support.hpp"
#include <boost/uuid/random_generator.hpp>
#include <boost/uuid/uuid.hpp>
#include <boost/uuid/uuid_io.hpp>
#include <catch2/catch_test_macros.hpp>
#include <chrono>
#include <optional>
#include <string>
#include <unordered_map>
#include <vector>

// Proves the stating end end to end over real NATS: the handler checks the write
// permission of the fixings and the reply decodes on the wire. The subjects are
// test-scoped, as the running service holds the real ones.

using namespace ores::logging;

namespace manual_fixing_handler_test {

using namespace std::chrono;
using ores::marketdata::messaging::clear_stated_fixing_request;
using ores::marketdata::messaging::clear_stated_fixing_response;
using ores::marketdata::messaging::state_fixing_request;
using ores::marketdata::messaging::state_fixing_response;

const std::string state_subject("ores.test.manual_fixing.state");
const std::string clear_subject("ores.test.manual_fixing.clear");
const std::string write_permission("marketdata::market_fixings:write");

const auto stated_day = year_month_day{year{2026}, October, day{23}};

struct stating_handler_fixture {
    ores::testing::scoped_database_helper db;
    ores::nats::service::client nats;
    std::optional<ores::security::jwt::jwt_authenticator> verifier;
    std::optional<ores::nats::service::subscription> state_sub;
    std::optional<ores::nats::service::subscription> clear_sub;
    boost::uuids::uuid party;
    std::string item;
    boost::uuids::uuid series_id;

    stating_handler_fixture()
        : nats(ores::testing::make_nats_options())
        , party(ores::marketdata::tests::system_party_of_the_test_tenant(db))
        , item("oresmd://fx/EUR?type=fixing&index=fx&source=HANDLER" +
               boost::uuids::to_string(boost::uuids::random_generator{}()).substr(0, 8) +
               "&ccy=USD") {
        auto generation = ores::testing::make_generation_context(db);
        auto series = ores::marketdata::generators::generate_synthetic_market_series(generation);
        series.party_id = party;
        series.oresmd_uri = item;
        series.series_subclass = "index_fixing";
        series.probability_measure = "physical";
        ores::marketdata::repository::market_series_repository{}.write(db.context(), series);
        series_id = series.id;

        nats.connect();
        REQUIRE(nats.is_connected());
        verifier = ores::security::jwt::jwt_authenticator::create_hs256(
            ores::marketdata::tests::test_secret,
            ores::marketdata::tests::test_issuer,
            ores::marketdata::tests::test_audience);
        state_sub = nats.queue_subscribe(
            state_subject, "ores.marketdata.service", [this](ores::nats::message msg) {
                ores::marketdata::messaging::manual_fixing_handler h(nats, db.context(), verifier);
                h.state(std::move(msg));
            });
        clear_sub = nats.queue_subscribe(
            clear_subject, "ores.marketdata.service", [this](ores::nats::message msg) {
                ores::marketdata::messaging::manual_fixing_handler h(nats, db.context(), verifier);
                h.clear(std::move(msg));
            });
    }

    std::unordered_map<std::string, std::string> bearer(const std::vector<std::string>& roles) {
        std::unordered_map<std::string, std::string> headers;
        headers[std::string(ores::nats::headers::authorization)] =
            std::string(ores::nats::headers::bearer_prefix) +
            ores::marketdata::tests::mint_token(
                db.tenant_id().to_string(), party, {boost::uuids::to_string(party)}, roles);
        return headers;
    }

    state_fixing_request statement_of(const std::string& value) {
        state_fixing_request req;
        req.item = item;
        req.fixing_date = stated_day;
        req.value = value;
        req.change_reason_code = "system.test";
        req.change_commentary = "the source stated no level for this day";
        return req;
    }

    ores::nats::message state(const state_fixing_request& req,
                              const std::vector<std::string>& roles) {
        return nats.request_sync(
            state_subject, ores::nats::default_wire_codec().encode(req), bearer(roles));
    }

    ores::nats::message clear(const std::vector<std::string>& roles) {
        clear_stated_fixing_request req;
        req.item = item;
        req.fixing_date = stated_day;
        return nats.request_sync(
            clear_subject, ores::nats::default_wire_codec().encode(req), bearer(roles));
    }
};

}

using manual_fixing_handler_test::clear_stated_fixing_response;
using manual_fixing_handler_test::stating_handler_fixture;
using manual_fixing_handler_test::state_fixing_response;
using manual_fixing_handler_test::stated_day;
using manual_fixing_handler_test::write_permission;

TEST_CASE("a_token_with_the_fixing_write_permission_states_the_day_over_nats",
          "[manual_fixing_handler][integration]") {
    auto lg(make_logger(test_suite));

    stating_handler_fixture f;
    const auto reply = f.state(f.statement_of("1.1234"), {write_permission});

    REQUIRE_FALSE(reply.headers.contains(std::string(ores::nats::headers::x_error)));
    const auto decoded = ores::nats::default_wire_codec().decode<state_fixing_response>(reply.data);
    REQUIRE(decoded);
    CHECK(decoded->success);

    const auto read = ores::marketdata::repository::fixing_read_repository{}.on_or_before(
        f.db.context(), f.series_id, stated_day, 1);
    REQUIRE(read.size() == 1);
    CHECK(read[0].value == "1.1234");
    CHECK(read[0].source == "manual.operator");
}

TEST_CASE("a_token_without_the_fixing_write_permission_is_refused_forbidden",
          "[manual_fixing_handler][integration]") {
    auto lg(make_logger(test_suite));

    stating_handler_fixture f;
    const auto reply = f.state(f.statement_of("1.1234"), {"marketdata::market_fixings:read"});

    REQUIRE(reply.headers.contains(std::string(ores::nats::headers::x_error)));
    CHECK(reply.headers.at(std::string(ores::nats::headers::x_error)) == "forbidden");

    const auto read = ores::marketdata::repository::fixing_read_repository{}.on_or_before(
        f.db.context(), f.series_id, stated_day, 1);
    CHECK(read.empty());
}

TEST_CASE("a_stated_day_is_released_over_nats", "[manual_fixing_handler][integration]") {
    auto lg(make_logger(test_suite));

    stating_handler_fixture f;
    const auto stated = f.state(f.statement_of("1.1234"), {write_permission});
    REQUIRE_FALSE(stated.headers.contains(std::string(ores::nats::headers::x_error)));

    const auto reply = f.clear({write_permission});
    REQUIRE_FALSE(reply.headers.contains(std::string(ores::nats::headers::x_error)));
    const auto decoded =
        ores::nats::default_wire_codec().decode<clear_stated_fixing_response>(reply.data);
    REQUIRE(decoded);
    CHECK(decoded->success);

    const auto read = ores::marketdata::repository::fixing_read_repository{}.on_or_before(
        f.db.context(), f.series_id, stated_day, 1);
    CHECK(read.empty());
}
