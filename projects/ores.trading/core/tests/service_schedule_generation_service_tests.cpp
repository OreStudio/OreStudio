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
#include "ores.testing/database_helper.hpp"
#include "ores.testing/make_generation_context.hpp"
#include "ores.trading.api/generators/swap_leg_generator.hpp"
#include "ores.trading.core/repository/generated_schedule_repository.hpp"
#include "ores.trading.core/repository/instrument_schedule_repository.hpp"
#include "ores.trading.core/repository/parent_scoped_queries.hpp"
#include "ores.trading.core/repository/swap_leg_repository.hpp"
#include "ores.trading.core/service/schedule_generation_service.hpp"
#include "trade_parent_seed.hpp"
#include <boost/uuid/random_generator.hpp>
#include <boost/uuid/uuid_io.hpp>
#include <catch2/catch_test_macros.hpp>
#include <chrono>
#include <cstdint>
#include <map>
#include <optional>
#include <set>
#include <string>
#include <vector>

namespace {

using ores::analytics::quant::domain::business_day_mask;
using ores::analytics::quant::domain::date_horizon;
using ores::testing::database_helper;
using ores::trading::domain::instrument_schedule;
using ores::trading::repository::instrument_schedule_repository;
using ores::trading::repository::read_generated_schedule_dates_by_trade_ids;
using ores::trading::service::business_day_port;
using ores::trading::service::index_convention_port;
using ores::trading::service::index_fixing_convention;
using ores::trading::service::schedule_generation_service;
using namespace std::chrono;

constexpr date_horizon schedule_generation_horizon{sys_days{year{2024} / January / 1},
                                                   sys_days{year{2060} / December / 31}};

/// A port whose every calendar closes at weekends alone.
struct schedule_generation_calendars final : business_day_port {
    bool unreadable = false;

    [[nodiscard]] std::vector<answer> of(std::span<const std::string> expressions,
                                         std::string_view) const override {
        const auto day_count = schedule_generation_horizon.day_count();
        std::vector<std::uint64_t> words((day_count + 63) / 64, 0);
        for (std::size_t bit = 0; bit < day_count; ++bit) {
            const weekday week_day{schedule_generation_horizon.first +
                                   days{static_cast<std::int64_t>(bit)}};
            if (week_day != Saturday && week_day != Sunday)
                words[bit / 64] |= std::uint64_t{1} << (bit % 64);
        }
        std::vector<answer> answers;
        if (unreadable) {
            answers.assign(expressions.size(),
                           std::unexpected{std::string{"the calendars could not be read"}});
            return answers;
        }
        for (const auto& expression : expressions)
            answers.emplace_back(ores::trading::service::read_calendar{
                .days = business_day_mask::from_words(schedule_generation_horizon, words),
                .codes = {expression}});
        return answers;
    }
};

/// A port that knows the indexes it is given.
struct schedule_generation_indexes final : index_convention_port {
    std::map<std::string, index_fixing_convention> known{
        {"oresmd://ir/EUR?type=fixing&index=ibor&name=EURIBOR&tenor=3M",
         {.observation = ores::analytics::quant::domain::fixing_observation::per_period,
          .fixing_calendar = "UK",
          .fixing_days = 2}}};

    [[nodiscard]] std::vector<answer> of(std::span<const std::string> addresses,
                                         std::string_view) const override {
        std::vector<answer> answers;
        for (const auto& address : addresses) {
            const auto found = known.find(address);
            if (found == known.end())
                answers.emplace_back(
                    std::unexpected{"no index convention states the address '" + address + "'"});
            else
                answers.emplace_back(found->second);
        }
        return answers;
    }
};

const std::string schedule_generation_index =
    "oresmd://ir/EUR?type=fixing&index=ibor&name=EURIBOR&tenor=3M";

struct schedule_generation_fixture final {
    database_helper h;
    boost::uuids::uuid activity_id = ores::trading::tests::write_parent_activity(h);
    boost::uuids::uuid trade_id = ores::trading::tests::write_parent_trade(h);
    boost::uuids::uuid party_id = boost::uuids::random_generator()();
    // The service stamps its rows with the actor of the context.
    ores::database::context ctx =
        h.context().with_party(h.tenant_id(), party_id, {party_id}, h.db_user());
    schedule_generation_calendars calendars;
    schedule_generation_indexes indexes;

    std::set<int> legs;

    /// Makes a leg a floating leg on an index, or replaces it. An empty index
    /// makes a fixed leg.
    void float_on(int leg, const std::string& index, std::optional<int> fixing_days = {}) {
        legs.insert(leg);
        auto gen = ores::testing::make_generation_context(h);
        auto row = ores::trading::generators::generate_synthetic_swap_leg(gen);
        row.identity.trade_id = trade_id;
        row.identity.leg_number = leg;
        row.identity.trade_activity_id = activity_id;
        row.identity.party_id = party_id;
        row.floating_index_code = index;
        row.fixing_days = fixing_days;
        row.is_in_arrears = false;
        row.fixing_calendar = std::nullopt;
        row.lookback = std::nullopt;
        row.rate_cutoff = std::nullopt;
        ores::trading::repository::swap_leg_repository().write(ctx, row);
    }

    /// The stated schedule of one leg.
    [[nodiscard]] instrument_schedule stated(int leg,
                                             year_month_day start,
                                             year_month_day end,
                                             const std::string& tenor,
                                             int sequence_number = 1,
                                             const std::string& kind = "rules") {
        instrument_schedule row;
        row.tenant_id = h.tenant_id();
        row.modified_by = h.db_user();
        row.performed_by = h.db_user();
        row.change_reason_code = "system.test";
        row.change_commentary = "Schedule generation test";
        row.trade_id = trade_id;
        row.trade_activity_id = activity_id;
        row.owner_role = "swap";
        row.owner_number = leg;
        row.schedule_role = "schedule";
        row.sequence_number = sequence_number;
        row.schedule_kind = kind;
        row.start_date = start;
        row.end_date = end;
        row.tenor = tenor;
        row.calendar = "TARGET";
        row.convention = "F";
        return row;
    }

    /// Writes the stated schedule of one leg, or replaces it.
    void state(int leg,
               year_month_day start,
               year_month_day end,
               const std::string& tenor,
               int sequence_number = 1,
               const std::string& kind = "rules") {
        if (!legs.contains(leg))
            float_on(leg, "");
        instrument_schedule_repository().write(
            ctx,
            stated(leg, start, end, tenor, sequence_number, kind),
            {ores::utility::domain::precondition_kind::any, std::nullopt});
    }

    [[nodiscard]] auto run() const {
        return schedule_generation_service(ctx, calendars, indexes).generate({trade_id}, "");
    }

    /// Writes a floating leg and its stated schedule as another party.
    void state_for_another_party(int leg) {
        const auto other = boost::uuids::random_generator()();
        const auto as_other = h.context().with_party(h.tenant_id(), other, {other}, h.db_user());
        auto gen = ores::testing::make_generation_context(h);
        auto row = ores::trading::generators::generate_synthetic_swap_leg(gen);
        row.identity.trade_id = trade_id;
        row.identity.leg_number = leg;
        row.identity.trade_activity_id = activity_id;
        row.identity.party_id = other;
        row.floating_index_code = schedule_generation_index;
        row.fixing_days = std::nullopt;
        row.is_in_arrears = false;
        row.fixing_calendar = std::nullopt;
        row.lookback = std::nullopt;
        row.rate_cutoff = std::nullopt;
        ores::trading::repository::swap_leg_repository().write(as_other, row);
        instrument_schedule_repository().write(
            as_other,
            stated(leg, year{2026} / February / 16, year{2026} / November / 16, "3M"),
            {ores::utility::domain::precondition_kind::any, std::nullopt});
    }

    /// A run by a caller of another party.
    [[nodiscard]] auto run_as_another_party() {
        const auto other = boost::uuids::random_generator()();
        const auto as_other = h.context().with_party(h.tenant_id(), other, {other}, h.db_user());
        return schedule_generation_service(as_other, calendars, indexes).generate({trade_id}, "");
    }

    [[nodiscard]] auto stored_dates() const {
        return read_generated_schedule_dates_by_trade_ids(ctx, {boost::uuids::to_string(trade_id)});
    }

    /// The stored dates of one kind, in the order of their sequence.
    [[nodiscard]] auto stored_dates_of(const std::string& kind) const {
        auto dates = stored_dates();
        std::erase_if(dates, [&kind](const auto& date) { return date.generated_kind != kind; });
        return dates;
    }

    [[nodiscard]] auto stored_headers() const {
        return ores::trading::repository::generated_schedule_repository().read_latest_by_trade_id(
            ctx, boost::uuids::to_string(trade_id), 0, 100);
    }
};

} // namespace

TEST_CASE("schedule_generation_stores_the_period_dates_of_each_leg", "[service]") {
    schedule_generation_fixture f;
    f.state(1, year{2026} / February / 14, year{2026} / November / 14, "3M");
    f.state(2, year{2027} / January / 15, year{2029} / January / 15, "1Y");

    const auto result = f.run();

    CHECK(result.refusals.empty());
    CHECK(result.schedules_written == 2);
    CHECK(result.dates_written == 7);
    CHECK(result.dates_retired == 0);

    const auto headers = f.stored_headers();
    REQUIRE(headers.size() == 2);
    for (const auto& header : headers) {
        CHECK(header.owner_role == "swap");
        CHECK(header.generated_kind == "period_dates");
        CHECK(header.source_schedule_role == "schedule");
        CHECK(header.source_sequence_number == 1);
        CHECK(header.horizon_first == year{2024} / January / 1);
        CHECK(header.horizon_last == year{2060} / December / 31);
        CHECK(header.calendar_codes == "TARGET");
        CHECK_FALSE(header.is_stale);
    }

    const auto dates = f.stored_dates();
    REQUIRE(dates.size() == 7);
    CHECK(dates[0].owner_number == 1);
    CHECK(dates[0].sequence_number == 1);
    CHECK(dates[0].schedule_date == year{2026} / February / 16);
    CHECK(dates[0].is_regular == true);
    CHECK(dates[3].sequence_number == 4);
    CHECK(dates[3].schedule_date == year{2026} / November / 16);
    CHECK_FALSE(dates[3].is_regular.has_value());
    CHECK(dates[4].owner_number == 2);
    CHECK(dates[4].sequence_number == 1);
    CHECK(dates[6].schedule_date == year{2029} / January / 15);
    CHECK_FALSE(dates[6].is_regular.has_value());
}

TEST_CASE("schedule_generation_retires_the_dates_a_shorter_run_does_not_reach", "[service]") {
    schedule_generation_fixture f;
    f.state(1, year{2027} / January / 15, year{2031} / January / 15, "1Y");
    REQUIRE(f.run().dates_written == 5);

    f.state(1, year{2027} / January / 15, year{2029} / January / 15, "1Y");
    const auto result = f.run();

    CHECK(result.schedules_written == 1);
    // The first two dates are held as generated. The third is now the last,
    // so it loses its flag and is written.
    CHECK(result.dates_written == 1);
    CHECK(result.dates_retired == 2);
    const auto dates = f.stored_dates();
    REQUIRE(dates.size() == 3);
    CHECK(dates.back().schedule_date == year{2029} / January / 15);
    CHECK_FALSE(dates.back().is_regular.has_value());
    CHECK(f.stored_headers().size() == 1);
}

TEST_CASE("schedule_generation_run_twice_stores_the_same_dates", "[service]") {
    schedule_generation_fixture f;
    f.state(1, year{2026} / February / 14, year{2026} / November / 14, "3M");
    REQUIRE(f.run().dates_written == 4);

    const auto result = f.run();

    CHECK(result.dates_written == 0);
    CHECK(result.dates_retired == 0);
    CHECK(f.stored_dates().size() == 4);
    CHECK(f.stored_headers().size() == 1);
}

TEST_CASE("schedule_generation_refuses_a_leg_and_stores_the_others", "[service]") {
    schedule_generation_fixture f;
    f.state(1, year{2026} / February / 14, year{2026} / November / 14, "3M");
    f.state(2, year{2055} / June / 15, year{2065} / June / 15, "1Y");
    f.state(3, year{2027} / January / 15, year{2029} / January / 15, "1Y", 1, "dates");

    const auto result = f.run();

    CHECK(result.schedules_written == 1);
    REQUIRE(result.refusals.size() == 2);
    CHECK(result.refusals[0].trade_id == f.trade_id);
    CHECK(result.refusals[0].owner_number == 2);
    CHECK(result.refusals[0].reason.find("2060-12-31") != std::string::npos);
    CHECK(result.refusals[1].owner_number == 3);
    CHECK(f.stored_dates().size() == 4);
}

TEST_CASE("schedule_generation_refuses_a_leg_of_several_schedule_blocks", "[service]") {
    schedule_generation_fixture f;
    f.state(1, year{2027} / January / 15, year{2028} / January / 15, "6M", 1);
    f.state(1, year{2028} / January / 15, year{2029} / January / 15, "1Y", 2);

    const auto result = f.run();

    CHECK(result.schedules_written == 0);
    REQUIRE(result.refusals.size() == 1);
    CHECK(result.refusals[0].owner_number == 1);
    CHECK(result.refusals[0].reason.find("2 schedule blocks") != std::string::npos);
    CHECK(f.stored_dates().empty());
}

TEST_CASE("schedule_generation_of_a_trade_with_no_schedule_stores_nothing", "[service]") {
    schedule_generation_fixture f;

    const auto result = f.run();

    CHECK(result.schedules_written == 0);
    CHECK(result.refusals.empty());
    CHECK(f.stored_dates().empty());
}

TEST_CASE("schedule_generation_marks_stale_what_it_stored_for_a_leg_it_now_refuses", "[service]") {
    schedule_generation_fixture f;
    f.state(1, year{2027} / January / 15, year{2029} / January / 15, "1Y");
    REQUIRE(f.run().schedules_written == 1);

    f.calendars.unreadable = true;
    const auto result = f.run();

    CHECK(result.schedules_written == 0);
    CHECK(result.schedules_marked_stale == 1);
    REQUIRE(result.refusals.size() == 1);
    const auto headers = f.stored_headers();
    REQUIRE(headers.size() == 1);
    CHECK(headers.front().is_stale);
    CHECK(f.stored_dates().size() == 3);

    CHECK(f.run().schedules_marked_stale == 0);

    f.calendars.unreadable = false;
    CHECK(f.run().schedules_written == 1);
    CHECK_FALSE(f.stored_headers().front().is_stale);
}

TEST_CASE("schedule_generation_of_a_trade_named_twice_generates_it_once", "[service]") {
    schedule_generation_fixture f;
    f.state(1, year{2026} / February / 14, year{2026} / November / 14, "3M");

    const auto result = schedule_generation_service(f.ctx, f.calendars, f.indexes)
                            .generate({f.trade_id, f.trade_id}, "");

    CHECK(result.schedules_written == 1);
    CHECK(result.dates_written == 4);
    CHECK(result.refusals.empty());
    CHECK(f.stored_dates().size() == 4);
}

TEST_CASE("schedule_generation_is_marked_stale_when_the_stated_schedule_changes", "[service]") {
    schedule_generation_fixture f;
    f.state(1, year{2027} / January / 15, year{2029} / January / 15, "1Y");
    f.state(2, year{2026} / February / 14, year{2026} / November / 14, "3M");
    REQUIRE(f.run().schedules_written == 2);

    f.state(1, year{2027} / January / 15, year{2030} / January / 15, "1Y");

    auto headers = f.stored_headers();
    REQUIRE(headers.size() == 2);
    for (const auto& header : headers)
        CHECK(header.is_stale == (header.owner_number == 1));
    CHECK(f.stored_dates().size() == 7);

    REQUIRE(f.run().schedules_written == 2);
    for (const auto& header : f.stored_headers())
        CHECK_FALSE(header.is_stale);
}

TEST_CASE("schedule_generation_is_marked_stale_for_each_leg_of_a_bulk_save", "[service]") {
    schedule_generation_fixture f;
    f.state(1, year{2027} / January / 15, year{2029} / January / 15, "1Y");
    f.state(2, year{2026} / February / 14, year{2026} / November / 14, "3M");
    f.state(3, year{2027} / January / 15, year{2028} / January / 15, "6M");
    REQUIRE(f.run().schedules_written == 3);

    const std::vector rows{
        f.stated(1, year{2027} / January / 15, year{2030} / January / 15, "1Y"),
        f.stated(2, year{2026} / February / 14, year{2027} / February / 14, "3M")};
    const ores::utility::domain::precondition replace{ores::utility::domain::precondition_kind::any,
                                                      std::nullopt};
    instrument_schedule_repository().write(f.ctx, rows, {replace, replace});

    const auto headers = f.stored_headers();
    REQUIRE(headers.size() == 3);
    for (const auto& header : headers)
        CHECK(header.is_stale == (header.owner_number != 3));
}

TEST_CASE("schedule_generation_stores_the_fixing_dates_of_a_floating_leg", "[service]") {
    schedule_generation_fixture f;
    f.state(1, year{2026} / February / 16, year{2026} / November / 16, "3M");
    f.state(2, year{2026} / February / 16, year{2026} / November / 16, "3M");
    f.float_on(1, schedule_generation_index);

    const auto result = f.run();

    CHECK(result.refusals.empty());
    CHECK(result.schedules_written == 3);
    CHECK(result.dates_written == 11);

    const auto fixings = f.stored_dates_of("fixing_dates");
    REQUIRE(fixings.size() == 3);
    CHECK(fixings[0].owner_number == 1);
    CHECK(fixings[0].sequence_number == 1);
    CHECK(fixings[0].schedule_date == year{2026} / February / 12);
    CHECK(fixings[1].schedule_date == year{2026} / May / 14);
    CHECK(fixings[2].schedule_date == year{2026} / August / 13);
    CHECK_FALSE(fixings[0].is_regular.has_value());

    std::size_t fixing_headers = 0;
    for (const auto& header : f.stored_headers()) {
        if (header.generated_kind != "fixing_dates")
            continue;
        ++fixing_headers;
        CHECK(header.owner_number == 1);
        CHECK(header.source_schedule_role == "schedule");
        CHECK(header.horizon_last == year{2060} / December / 31);
        CHECK(header.calendar_codes == "TARGET,UK");
        CHECK_FALSE(header.is_stale);
    }
    CHECK(fixing_headers == 1);
}

TEST_CASE("schedule_generation_uses_the_fixing_days_the_leg_states", "[service]") {
    schedule_generation_fixture f;
    f.state(1, year{2026} / February / 16, year{2026} / November / 16, "3M");
    f.float_on(1, schedule_generation_index, 0);

    REQUIRE(f.run().refusals.empty());

    const auto fixings = f.stored_dates_of("fixing_dates");
    REQUIRE(fixings.size() == 3);
    CHECK(fixings[0].schedule_date == year{2026} / February / 16);
    CHECK(fixings[1].schedule_date == year{2026} / May / 18);
}

TEST_CASE("schedule_generation_keeps_the_period_dates_of_a_leg_with_no_fixing_dates", "[service]") {
    schedule_generation_fixture f;
    f.state(1, year{2026} / February / 16, year{2026} / November / 16, "3M");
    f.float_on(1, schedule_generation_index);
    REQUIRE(f.run().schedules_written == 2);

    f.indexes.known.clear();
    const auto result = f.run();

    REQUIRE(result.refusals.size() == 1);
    CHECK(result.refusals[0].owner_number == 1);
    CHECK(result.refusals[0].reason.starts_with("fixing dates: "));
    CHECK(result.refusals[0].reason.find("EURIBOR") != std::string::npos);
    CHECK(result.schedules_written == 1);
    CHECK(result.schedules_marked_stale == 1);
    CHECK(f.stored_dates_of("period_dates").size() == 4);
    for (const auto& header : f.stored_headers())
        CHECK(header.is_stale == (header.generated_kind == "fixing_dates"));
}

TEST_CASE("schedule_generation_fixing_dates_are_marked_stale_when_the_leg_changes", "[service]") {
    schedule_generation_fixture f;
    f.state(1, year{2026} / February / 16, year{2026} / November / 16, "3M");
    f.float_on(1, schedule_generation_index);
    REQUIRE(f.run().schedules_written == 2);

    f.float_on(1, schedule_generation_index, 0);

    REQUIRE(f.stored_headers().size() == 2);
    for (const auto& header : f.stored_headers())
        CHECK(header.is_stale == (header.generated_kind == "fixing_dates"));
    CHECK(f.stored_dates_of("fixing_dates").size() == 3);

    const auto result = f.run();

    CHECK(result.schedules_written == 2);
    CHECK(result.schedules_marked_stale == 0);
    for (const auto& header : f.stored_headers())
        CHECK_FALSE(header.is_stale);
    CHECK(f.stored_dates_of("fixing_dates").front().schedule_date == year{2026} / February / 16);
}

TEST_CASE("schedule_generation_leaves_stale_the_fixing_dates_of_a_leg_that_stops_floating",
          "[service]") {
    schedule_generation_fixture f;
    f.state(1, year{2026} / February / 16, year{2026} / November / 16, "3M");
    f.float_on(1, schedule_generation_index);
    REQUIRE(f.run().schedules_written == 2);

    f.float_on(1, "");
    const auto result = f.run();

    CHECK(result.refusals.empty());
    CHECK(result.schedules_written == 1);
    REQUIRE(f.stored_headers().size() == 2);
    for (const auto& header : f.stored_headers())
        CHECK(header.is_stale == (header.generated_kind == "fixing_dates"));
}

TEST_CASE("schedule_generation_makes_current_the_fixing_dates_of_a_leg_that_floats_again",
          "[service]") {
    schedule_generation_fixture f;
    f.state(1, year{2026} / February / 16, year{2026} / November / 16, "3M");
    f.float_on(1, schedule_generation_index);
    REQUIRE(f.run().schedules_written == 2);
    f.float_on(1, "");
    REQUIRE(f.run().schedules_written == 1);

    f.float_on(1, schedule_generation_index);
    const auto result = f.run();

    // The dates of the stale schedule are still held, so none is written, and
    // the schedule is current again.
    CHECK(result.schedules_written == 2);
    CHECK(result.dates_written == 0);
    CHECK(f.stored_dates_of("fixing_dates").size() == 3);
    for (const auto& header : f.stored_headers())
        CHECK_FALSE(header.is_stale);
}

TEST_CASE("schedule_generation_retires_the_fixing_dates_a_shorter_schedule_does_not_reach",
          "[service]") {
    schedule_generation_fixture f;
    f.state(1, year{2026} / February / 16, year{2026} / November / 16, "3M");
    f.float_on(1, schedule_generation_index);
    REQUIRE(f.run().dates_written == 7);

    f.state(1, year{2026} / February / 16, year{2026} / August / 17, "3M");
    const auto result = f.run();

    // The fixing dates and the first two period dates are held as generated.
    // The third period date is now the last, so it loses its flag and is
    // written.
    CHECK(result.dates_written == 1);
    CHECK(result.dates_retired == 2);
    CHECK(f.stored_dates_of("fixing_dates").size() == 2);
}

TEST_CASE("schedule_generation_leaves_out_a_trade_of_another_party", "[service]") {
    schedule_generation_fixture f;
    f.float_on(1, schedule_generation_index);
    f.state(1, year{2026} / February / 16, year{2026} / November / 16, "3M");

    const auto result = f.run_as_another_party();

    CHECK(result.schedules_written == 0);
    CHECK(result.dates_written == 0);
    CHECK(result.refusals.empty());
    CHECK(f.stored_headers().empty());
    CHECK(f.stored_dates().empty());
}

TEST_CASE("schedule_generation_generates_only_the_legs_the_caller_can_read", "[service]") {
    schedule_generation_fixture f;
    f.float_on(1, schedule_generation_index);
    f.state(1, year{2026} / February / 16, year{2026} / November / 16, "3M");
    f.state_for_another_party(2);

    const auto result = f.run();

    CHECK(result.schedules_written == 2);
    CHECK(result.refusals.empty());
    const auto headers = f.stored_headers();
    REQUIRE(headers.size() == 2);
    CHECK(headers[0].owner_number == 1);
    CHECK(headers[1].owner_number == 1);
}

TEST_CASE("schedule_generation_writes_no_date_the_store_already_holds", "[service]") {
    schedule_generation_fixture f;
    f.float_on(1, schedule_generation_index);
    f.state(1, year{2026} / February / 16, year{2026} / November / 16, "3M");
    REQUIRE(f.run().dates_written == 7);
    const auto first = f.stored_dates();

    const auto result = f.run();

    CHECK(result.dates_written == 0);
    CHECK(result.schedules_written == 2);
    const auto second = f.stored_dates();
    REQUIRE(second.size() == first.size());
    for (std::size_t i = 0; i < first.size(); ++i)
        CHECK(second[i].id == first[i].id);
}
