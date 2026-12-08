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
#include "ores.analytics.quant/domain/business_day_mask.hpp"
#include "ores.trading.core/service/fixing_date_generation.hpp"
#include <catch2/catch_test_macros.hpp>
#include <chrono>
#include <cstdint>
#include <initializer_list>
#include <map>
#include <memory>
#include <optional>
#include <stdexcept>
#include <string>
#include <vector>

namespace {

using ores::analytics::quant::domain::business_day_mask;
using ores::analytics::quant::domain::date_horizon;
using ores::analytics::quant::domain::fixing_observation;
using ores::trading::domain::swap_leg;
using ores::trading::service::business_day_port;
using ores::trading::service::generate_fixing_dates;
using ores::trading::service::generated_period_dates;
using ores::trading::service::index_convention_port;
using ores::trading::service::index_fixing_convention;
using namespace std::chrono;

constexpr date_horizon fixing_generation_horizon{sys_days{year{2026} / January / 1},
                                                 sys_days{year{2027} / December / 31}};

/// A port whose every calendar closes at weekends alone, and that has no
/// answer for the calendar named NONE.
struct fixing_generation_calendars final : business_day_port {
    mutable std::vector<std::vector<std::string>> asked;

    [[nodiscard]] std::vector<answer> of(std::span<const std::string> expressions,
                                         std::string_view) const override {
        asked.emplace_back(expressions.begin(), expressions.end());
        const auto day_count = fixing_generation_horizon.day_count();
        std::vector<std::uint64_t> words((day_count + 63) / 64, 0);
        for (std::size_t bit = 0; bit < day_count; ++bit) {
            const weekday week_day{fixing_generation_horizon.first +
                                   days{static_cast<std::int64_t>(bit)}};
            if (week_day != Saturday && week_day != Sunday)
                words[bit / 64] |= std::uint64_t{1} << (bit % 64);
        }
        std::vector<answer> answers;
        for (const auto& expression : expressions) {
            if (expression == "NONE")
                answers.emplace_back(std::unexpected{std::string{"calendar 'NONE' has no days"}});
            else
                answers.emplace_back(
                    business_day_mask::from_words(fixing_generation_horizon, words));
        }
        return answers;
    }
};

/// A port that knows a term index and an overnight index.
struct fixing_generation_indexes final : index_convention_port {
    mutable std::vector<std::vector<std::string>> asked;
    mutable std::string token;

    [[nodiscard]] std::vector<answer> of(std::span<const std::string> addresses,
                                         std::string_view actor_token) const override {
        asked.emplace_back(addresses.begin(), addresses.end());
        token = actor_token;
        std::vector<answer> answers;
        for (const auto& address : addresses) {
            if (address == "TERM")
                answers.emplace_back(
                    index_fixing_convention{.observation = fixing_observation::per_period,
                                            .fixing_calendar = "IDX",
                                            .fixing_days = 2});
            else if (address == "OVERNIGHT")
                answers.emplace_back(
                    index_fixing_convention{.observation = fixing_observation::daily,
                                            .fixing_calendar = "IDX",
                                            .fixing_days = 0});
            else if (address == "BARE")
                answers.emplace_back(
                    index_fixing_convention{.observation = fixing_observation::per_period,
                                            .fixing_calendar = "",
                                            .fixing_days = 2});
            else
                answers.emplace_back(
                    std::unexpected{"no index convention states '" + address + "'"});
        }
        return answers;
    }
};

swap_leg fixing_generation_leg(const std::string& index) {
    swap_leg leg;
    leg.floating_index_code = index;
    return leg;
}

/// Period schedules as the period generation answers them.
generated_period_dates
fixing_generation_periods(std::initializer_list<std::vector<year_month_day>> schedules) {
    generated_period_dates periods;
    for (const auto& schedule : schedules) {
        periods.source.push_back(periods.source.size());
        periods.horizon.push_back(fixing_generation_horizon);
        for (const auto& date : schedule)
            periods.dates.emplace_back(sys_days{date});
        periods.ends.push_back(periods.dates.size());
    }
    periods.regular = std::make_unique<bool[]>(periods.dates.size());
    return periods;
}

const std::vector<year_month_day> fixing_generation_quarters{
    year{2026} / March / 2, year{2026} / June / 2, year{2026} / September / 2};

struct fixing_generation_fixture final {
    fixing_generation_calendars calendars;
    fixing_generation_indexes indexes;

    [[nodiscard]] auto run(const generated_period_dates& periods,
                           const std::vector<const swap_leg*>& legs) const {
        return generate_fixing_dates(periods, legs, indexes, calendars, "the caller");
    }
};

std::vector<year_month_day> fixing_generation_days(const std::vector<sys_days>& dates) {
    return {dates.begin(), dates.end()};
}

} // namespace

TEST_CASE("fixing_dates_of_a_term_leg_use_the_lag_and_calendar_of_its_index", "[service]") {
    const fixing_generation_fixture f;
    const auto periods = fixing_generation_periods({fixing_generation_quarters});
    const auto leg = fixing_generation_leg("TERM");

    const auto fixings = f.run(periods, {&leg});

    CHECK(fixings.refusals.empty());
    REQUIRE(fixings.source == std::vector<std::size_t>{0});
    CHECK(fixings.ends == std::vector<std::size_t>{2});
    CHECK(fixing_generation_days(fixings.dates) ==
          std::vector<year_month_day>{year{2026} / February / 26, year{2026} / May / 29});
    CHECK(fixings.horizon[0].first == fixing_generation_horizon.first);
    CHECK(f.calendars.asked == std::vector<std::vector<std::string>>{{"IDX"}});
    CHECK(f.indexes.token == "the caller");
}

TEST_CASE("fixing_dates_use_what_the_leg_states_before_what_its_index_states", "[service]") {
    const fixing_generation_fixture f;
    const auto periods = fixing_generation_periods({fixing_generation_quarters});
    auto leg = fixing_generation_leg("TERM");
    leg.fixing_days = 1;
    leg.fixing_calendar = "LEG";
    leg.is_in_arrears = true;

    const auto fixings = f.run(periods, {&leg});

    CHECK(fixings.refusals.empty());
    CHECK(fixing_generation_days(fixings.dates) ==
          std::vector<year_month_day>{year{2026} / June / 1, year{2026} / September / 1});
    CHECK(f.calendars.asked == std::vector<std::vector<std::string>>{{"LEG"}});
}

TEST_CASE("fixing_dates_with_no_lag_move_to_the_preceding_business_day", "[service]") {
    const fixing_generation_fixture f;
    const auto periods =
        fixing_generation_periods({{year{2026} / March / 7, year{2026} / June / 8}});
    auto leg = fixing_generation_leg("TERM");
    leg.fixing_days = 0;

    const auto fixings = f.run(periods, {&leg});

    CHECK(fixing_generation_days(fixings.dates) ==
          std::vector<year_month_day>{year{2026} / March / 6});
}

TEST_CASE("fixing_dates_of_an_overnight_leg_are_the_business_days_of_each_period", "[service]") {
    const fixing_generation_fixture f;
    const auto periods =
        fixing_generation_periods({{year{2026} / March / 5, year{2026} / March / 10}});
    auto leg = fixing_generation_leg("OVERNIGHT");
    leg.fixing_days = 2;

    const auto fixings = f.run(periods, {&leg});

    CHECK(fixings.refusals.empty());
    CHECK(fixing_generation_days(fixings.dates) ==
          std::vector<year_month_day>{
              year{2026} / March / 5, year{2026} / March / 6, year{2026} / March / 9});
}

TEST_CASE("fixing_dates_are_derived_for_floating_legs_alone_and_ask_refdata_once", "[service]") {
    const fixing_generation_fixture f;
    const auto periods = fixing_generation_periods(
        {fixing_generation_quarters, fixing_generation_quarters, fixing_generation_quarters});
    const auto first = fixing_generation_leg("TERM");
    const auto third = fixing_generation_leg("TERM");

    const auto fixings = f.run(periods, {&first, nullptr, &third});

    CHECK(fixings.source == std::vector<std::size_t>{0, 2});
    CHECK(fixings.ends == std::vector<std::size_t>{2, 4});
    CHECK(f.indexes.asked == std::vector<std::vector<std::string>>{{"TERM"}});
    CHECK(f.calendars.asked.size() == 1);
}

TEST_CASE("fixing_dates_ask_nothing_when_no_leg_floats", "[service]") {
    const fixing_generation_fixture f;
    const auto periods = fixing_generation_periods({fixing_generation_quarters});

    const auto fixings = f.run(periods, {nullptr});

    CHECK(fixings.source.empty());
    CHECK(f.indexes.asked.empty());
    CHECK(f.calendars.asked.empty());
}

TEST_CASE("fixing_dates_refuse_a_leg_and_still_derive_the_others", "[service]") {
    const fixing_generation_fixture f;
    const auto periods = fixing_generation_periods({fixing_generation_quarters,
                                                    fixing_generation_quarters,
                                                    fixing_generation_quarters,
                                                    fixing_generation_quarters,
                                                    fixing_generation_quarters,
                                                    fixing_generation_quarters});
    const auto unknown = fixing_generation_leg("UNKNOWN");
    auto unreadable = fixing_generation_leg("TERM");
    unreadable.fixing_calendar = "NONE";
    auto negative = fixing_generation_leg("TERM");
    negative.fixing_days = -1;
    auto lookback = fixing_generation_leg("OVERNIGHT");
    lookback.lookback = "2D";
    const auto bare = fixing_generation_leg("BARE");
    const auto good = fixing_generation_leg("TERM");

    const auto fixings =
        f.run(periods, {&unknown, &unreadable, &negative, &lookback, &bare, &good});

    REQUIRE(fixings.refusals.size() == 5);
    CHECK(fixings.refusals[0].row == 0);
    CHECK(fixings.refusals[0].reason.find("'UNKNOWN'") != std::string::npos);
    CHECK(fixings.refusals[1].row == 1);
    CHECK(fixings.refusals[1].reason.find("'NONE'") != std::string::npos);
    CHECK(fixings.refusals[2].row == 2);
    CHECK(fixings.refusals[2].reason.find("-1 days") != std::string::npos);
    CHECK(fixings.refusals[3].row == 3);
    CHECK(fixings.refusals[3].reason.find("lookback") != std::string::npos);
    CHECK(fixings.refusals[4].row == 4);
    CHECK(fixings.refusals[4].reason.find("fixing calendar") != std::string::npos);
    CHECK(fixings.source == std::vector<std::size_t>{5});
    CHECK(fixings.dates.size() == 2);
}

TEST_CASE("fixing_dates_refuse_the_one_leg_that_leaves_the_horizon", "[service]") {
    const fixing_generation_fixture f;
    const auto periods =
        fixing_generation_periods({fixing_generation_quarters,
                                   {year{2026} / January / 1, year{2026} / April / 1},
                                   fixing_generation_quarters});
    const auto leg = fixing_generation_leg("TERM");

    const auto fixings = f.run(periods, {&leg, &leg, &leg});

    REQUIRE(fixings.refusals.size() == 1);
    CHECK(fixings.refusals[0].row == 1);
    CHECK(fixings.source == std::vector<std::size_t>{0, 2});
    CHECK(fixings.ends == std::vector<std::size_t>{2, 4});
    CHECK(fixings.dates[2] == fixings.dates[0]);
}

TEST_CASE("fixing_dates_need_one_leg_entry_for_each_period_schedule", "[service]") {
    const fixing_generation_fixture f;
    const auto periods = fixing_generation_periods({fixing_generation_quarters});

    CHECK_THROWS_AS(f.run(periods, {}), std::invalid_argument);
}
