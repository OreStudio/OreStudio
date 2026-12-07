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
#include "ores.analytics.quant/domain/business_day_calendar_set.hpp"
#include "ores.analytics.quant/domain/business_day_mask.hpp"
#include "ores.analytics.quant/domain/calendar_ruleset.hpp"
#include "ores.analytics.quant/domain/date_convention.hpp"
#include "ores.analytics.quant/service/calendar_arithmetic.hpp"
#include "ores.analytics.quant/service/calendar_rule_engine.hpp"
#include "ores.analytics.quant/service/fixing_dates.hpp"
#include "ores.analytics.quant/service/quantlib_calendar_rulesets.hpp"
#include "ores.analytics.quant/service/schedule_construction.hpp"
#include <algorithm>
#include <array>
#include <bitset>
#include <catch2/catch_test_macros.hpp>
#include <iterator>
#include <memory>
#include <vector>

/*
 * The rules are the ones QuantLib states in FloatingRateCoupon and
 * OvernightIndexedCoupon. Its test suite states no table of fixing dates for
 * them, so the expected dates here are derived by hand from a calendar of
 * 2026, and each case names the holiday that decides it.
 */

namespace {

using ores::analytics::quant::domain::business_day_calendar_set;
using ores::analytics::quant::domain::business_day_convention;
using ores::analytics::quant::domain::business_day_mask;
using ores::analytics::quant::domain::calendar_date_row;
using ores::analytics::quant::domain::calendar_ruleset;
using ores::analytics::quant::domain::date_generation_rule;
using ores::analytics::quant::domain::date_horizon;
using ores::analytics::quant::domain::date_period;
using ores::analytics::quant::domain::fixing_observation;
using ores::analytics::quant::domain::horizon_exceeded;
using ores::analytics::quant::domain::period_unit;
using ores::analytics::quant::service::calendar_arithmetic;
using ores::analytics::quant::service::calendar_rule_engine;
using ores::analytics::quant::service::construct_schedules;
using ores::analytics::quant::service::derive_fixing_dates;
using ores::analytics::quant::service::fixing_rule_columns;
using ores::analytics::quant::service::quantlib_calendar_rulesets;
using ores::analytics::quant::service::schedule_date_bound;

using namespace std::chrono;

constexpr std::uint32_t fixing_target = 0;
constexpr std::uint32_t fixing_government_bond = 1;

constexpr date_horizon fixing_horizon{sys_days{year{2025} / January / 1},
                                      sys_days{year{2027} / December / 31}};

/// TARGET and the United States government bond calendar: the calendars the
/// euro term rates and the dollar overnight rate fix on.
const business_day_calendar_set& fixing_calendar_set() {
    static const business_day_calendar_set set = [] {
        const std::vector<calendar_ruleset> rulesets = {
            quantlib_calendar_rulesets::target(),
            quantlib_calendar_rulesets::united_states_government_bond(),
        };
        const auto holidays = calendar_rule_engine::instantiate_holidays_batch(
            rulesets, year_month_day{fixing_horizon.first}, year_month_day{fixing_horizon.last});
        std::vector<calendar_date_row> rows;
        for (const auto& holiday : holidays)
            rows.push_back({holiday.calendar_index, holiday.date});
        std::vector<std::bitset<7>> weekend_masks;
        for (const auto& ruleset : rulesets)
            weekend_masks.push_back(ruleset.weekend_mask);
        return business_day_calendar_set::from_rows(
            rows, rulesets.size(), std::move(weekend_masks));
    }();
    return set;
}

const std::vector<business_day_mask>& fixing_calendars() {
    static const std::vector<business_day_mask> masks = {
        business_day_mask::from_calendar(fixing_calendar_set(), fixing_target, fixing_horizon),
        business_day_mask::from_calendar(
            fixing_calendar_set(), fixing_government_bond, fixing_horizon),
    };
    return masks;
}

struct fixing_leg final {
    std::vector<year_month_day> schedule;
    fixing_observation observation;
    int lag_days;
    business_day_convention convention;
    std::uint32_t calendar;
    bool in_arrears = false;
};

std::vector<std::vector<year_month_day>> fixings_of_legs(const std::vector<fixing_leg>& legs) {
    std::vector<sys_days> schedule_dates;
    std::vector<std::size_t> schedule_ends;
    std::vector<fixing_observation> observation;
    std::vector<int> lag_days;
    std::vector<business_day_convention> convention;
    std::vector<std::uint32_t> calendar;
    const auto in_arrears = std::make_unique<bool[]>(legs.size());
    for (std::size_t i = 0; i < legs.size(); ++i) {
        for (const auto date : legs[i].schedule)
            schedule_dates.push_back(sys_days{date});
        schedule_ends.push_back(schedule_dates.size());
        observation.push_back(legs[i].observation);
        lag_days.push_back(legs[i].lag_days);
        convention.push_back(legs[i].convention);
        calendar.push_back(legs[i].calendar);
        in_arrears[i] = legs[i].in_arrears;
    }

    std::vector<sys_days> dates;
    std::vector<std::size_t> ends;
    const auto result = derive_fixing_dates(schedule_dates,
                                            schedule_ends,
                                            {observation,
                                             lag_days,
                                             convention,
                                             std::span<const bool>{in_arrears.get(), legs.size()},
                                             calendar},
                                            fixing_calendars(),
                                            std::back_inserter(dates),
                                            std::back_inserter(ends));
    REQUIRE(result.date_count == dates.size());
    REQUIRE(ends.size() == legs.size());

    std::vector<std::vector<year_month_day>> fixings;
    std::size_t begin = 0;
    for (const auto end : ends) {
        fixings.emplace_back(dates.begin() + static_cast<std::ptrdiff_t>(begin),
                             dates.begin() + static_cast<std::ptrdiff_t>(end));
        begin = end;
    }
    return fixings;
}

std::vector<year_month_day> fixings_of(const fixing_leg& leg) {
    return fixings_of_legs({leg}).front();
}

constexpr auto fixing_preceding = business_day_convention::preceding;
constexpr auto fixing_following = business_day_convention::following;
constexpr auto fixing_modified_following = business_day_convention::modified_following;

} // namespace

TEST_CASE("a term-rate leg fixes once per period, the lag before its start", "[fixing_dates]") {
    const std::vector<year_month_day> schedule = {
        year{2026} / January / 15, year{2026} / July / 15, year{2027} / January / 15};

    const auto in_advance =
        fixings_of({schedule, fixing_observation::per_period, 2, fixing_preceding, fixing_target});
    CHECK(in_advance ==
          std::vector<year_month_day>{year{2026} / January / 13, year{2026} / July / 13});

    const auto in_arrears = fixings_of(
        {schedule, fixing_observation::per_period, 2, fixing_preceding, fixing_target, true});
    CHECK(in_arrears ==
          std::vector<year_month_day>{year{2026} / July / 13, year{2027} / January / 13});
}

TEST_CASE("a fixing lag counts business days of the fixing calendar", "[fixing_dates]") {
    // Tuesday 7 April 2026 follows Easter Monday and Good Friday, so two
    // TARGET business days back is Wednesday 1 April.
    CHECK(fixings_of({{year{2026} / April / 7, year{2026} / July / 7},
                      fixing_observation::per_period,
                      2,
                      fixing_preceding,
                      fixing_target}) == std::vector<year_month_day>{year{2026} / April / 1});

    // Saturday 2 May 2026 is not a business day and Friday 1 May is Labour
    // Day. The walk starts from the Saturday as it stands: Thursday 30 April,
    // then Wednesday 29.
    CHECK(fixings_of({{year{2026} / May / 2, year{2026} / August / 3},
                      fixing_observation::per_period,
                      2,
                      fixing_preceding,
                      fixing_target}) == std::vector<year_month_day>{year{2026} / April / 29});
}

TEST_CASE("a lag of zero moves the reference date by the convention of the leg", "[fixing_dates]") {
    const std::vector<year_month_day> schedule = {year{2026} / May / 2, year{2026} / August / 3};

    CHECK(fixings_of(
              {schedule, fixing_observation::per_period, 0, fixing_preceding, fixing_target}) ==
          std::vector<year_month_day>{year{2026} / April / 30});
    CHECK(fixings_of(
              {schedule, fixing_observation::per_period, 0, fixing_following, fixing_target}) ==
          std::vector<year_month_day>{year{2026} / May / 4});
}

TEST_CASE("the mask form of the lag agrees with the single-date advance", "[fixing_dates]") {
    // Every day of 2026 as a period start, on both calendars, for lags of
    // zero to five business days.
    std::size_t disagreements = 0;
    for (const auto calendar : {fixing_target, fixing_government_bond}) {
        for (int lag = 0; lag <= 5; ++lag) {
            std::vector<year_month_day> schedule;
            for (auto day = sys_days{year{2026} / January / 1};
                 day <= sys_days{year{2026} / December / 31};
                 ++day)
                schedule.emplace_back(day);

            const auto fixings = fixings_of(
                {schedule, fixing_observation::per_period, lag, fixing_preceding, calendar});
            REQUIRE(fixings.size() + 1 == schedule.size());
            for (std::size_t i = 0; i < fixings.size(); ++i) {
                const auto expected = calendar_arithmetic::advance(schedule[i],
                                                                   {period_unit::day, -lag},
                                                                   fixing_preceding,
                                                                   false,
                                                                   calendar,
                                                                   fixing_calendar_set());
                if (fixings[i] != expected)
                    ++disagreements;
            }
        }
    }
    CHECK(disagreements == 0);
}

TEST_CASE("an overnight leg fixes on every value date of a period but the last", "[fixing_dates]") {
    // Friday 3 July 2026 is the observed Independence Day, so the week from
    // Monday 29 June to Monday 6 July has five value dates and four fixings.
    const auto fixings = fixings_of({{year{2026} / June / 29, year{2026} / July / 6},
                                     fixing_observation::daily,
                                     0,
                                     fixing_following,
                                     fixing_government_bond});

    const std::vector<year_month_day> expected = {
        year{2026} / June / 29,
        year{2026} / June / 30,
        year{2026} / July / 1,
        year{2026} / July / 2,
    };
    CHECK(fixings == expected);
}

TEST_CASE("neighbouring periods of an overnight leg share no fixing date", "[fixing_dates]") {
    const auto fixings =
        fixings_of({{year{2026} / June / 29, year{2026} / July / 1, year{2026} / July / 7},
                    fixing_observation::daily,
                    0,
                    fixing_following,
                    fixing_government_bond});

    const std::vector<year_month_day> expected = {
        year{2026} / June / 29,
        year{2026} / June / 30,
        year{2026} / July / 1,
        year{2026} / July / 2,
        year{2026} / July / 6,
    };
    CHECK(fixings == expected);
}

TEST_CASE("a lookback walks each overnight fixing back from its value date", "[fixing_dates]") {
    const auto fixings = fixings_of({{year{2026} / June / 29, year{2026} / July / 6},
                                     fixing_observation::daily,
                                     2,
                                     fixing_following,
                                     fixing_government_bond});

    const std::vector<year_month_day> expected = {
        year{2026} / June / 25,
        year{2026} / June / 26,
        year{2026} / June / 29,
        year{2026} / June / 30,
    };
    CHECK(fixings == expected);
}

TEST_CASE("a period end off the fixing calendar moves by the convention of the leg",
          "[fixing_dates]") {
    // Saturday 4 July 2026 follows to Monday 6, so the value dates are the
    // 6th, the 7th and the 8th.
    CHECK(fixings_of({{year{2026} / July / 4, year{2026} / July / 8},
                      fixing_observation::daily,
                      0,
                      fixing_following,
                      fixing_government_bond}) ==
          std::vector<year_month_day>{year{2026} / July / 6, year{2026} / July / 7});

    // It precedes to Thursday 2, because Friday 3 is the holiday.
    CHECK(fixings_of({{year{2026} / July / 4, year{2026} / July / 8},
                      fixing_observation::daily,
                      0,
                      fixing_preceding,
                      fixing_government_bond}) ==
          std::vector<year_month_day>{
              year{2026} / July / 2, year{2026} / July / 6, year{2026} / July / 7});
}

TEST_CASE("the value dates of an overnight period ascend across a month end", "[fixing_dates]") {
    // Saturday 30 and Sunday 31 May 2026 end their month, so modified
    // following moves both back to Friday 29 and not on to Monday 1 June.
    CHECK(fixings_of({{year{2026} / May / 28, year{2026} / June / 3},
                      fixing_observation::daily,
                      0,
                      fixing_modified_following,
                      fixing_target}) == std::vector<year_month_day>{year{2026} / May / 28,
                                                                     year{2026} / May / 29,
                                                                     year{2026} / June / 1,
                                                                     year{2026} / June / 2});

    // Saturday 1 and Sunday 2 August 2026 start their month, so modified
    // preceding moves both on to Monday 3 and not back to Friday 31 July.
    CHECK(fixings_of({{year{2026} / July / 30, year{2026} / August / 5},
                      fixing_observation::daily,
                      0,
                      business_day_convention::modified_preceding,
                      fixing_target}) == std::vector<year_month_day>{year{2026} / July / 30,
                                                                     year{2026} / July / 31,
                                                                     year{2026} / August / 3,
                                                                     year{2026} / August / 4});

    // Every convention, over every week of 2026 on both calendars: the
    // fixing dates of a period never repeat and never step back.
    for (const auto convention : {business_day_convention::unadjusted,
                                  fixing_following,
                                  fixing_modified_following,
                                  fixing_preceding,
                                  business_day_convention::modified_preceding,
                                  business_day_convention::nearest,
                                  business_day_convention::half_month_modified_following}) {
        for (const auto calendar : {fixing_target, fixing_government_bond}) {
            std::vector<year_month_day> schedule;
            for (auto day = sys_days{year{2026} / January / 5};
                 day <= sys_days{year{2026} / December / 28};
                 day += days{7})
                schedule.emplace_back(day);
            const auto fixings =
                fixings_of({schedule, fixing_observation::daily, 0, convention, calendar});
            CHECK(std::ranges::is_sorted(fixings));
            CHECK(std::ranges::adjacent_find(fixings) == fixings.end());
        }
    }
}

TEST_CASE("an overnight period between business days fixes on each business day in it",
          "[fixing_dates]") {
    // A year of TARGET days, counted one at a time.
    const year_month_day start = year{2026} / January / 5;
    const year_month_day end = year{2027} / January / 5;
    std::vector<year_month_day> expected;
    for (auto day = sys_days{start}; day < sys_days{end}; ++day) {
        if (fixing_calendar_set().is_business_day(fixing_target, year_month_day{day}))
            expected.emplace_back(day);
    }

    for (const auto convention : {fixing_following, fixing_modified_following, fixing_preceding}) {
        CHECK(fixings_of({{start, end}, fixing_observation::daily, 0, convention, fixing_target}) ==
              expected);
    }
    CHECK(expected.size() == 256);
}

TEST_CASE("fixing dates are derived from the schedule a batch of legs was built with",
          "[fixing_dates]") {
    // One quarterly leg of a year, built and then read: no date is generated
    // a second time.
    const std::array effective = {sys_days{year{2026} / January / 15}};
    const std::array termination = {sys_days{year{2027} / January / 15}};
    const std::array tenor = {date_period{period_unit::month, 3}};
    const std::array rule = {date_generation_rule::forward};
    const std::array end_of_month = {false};
    const std::array convention = {fixing_modified_following};
    const std::array calendar = {fixing_target};
    const ores::analytics::quant::service::schedule_rule_columns legs{
        effective, termination, tenor, rule, end_of_month};

    std::vector<sys_days> schedule(schedule_date_bound(legs));
    std::array<bool, 32> regular{};
    std::array<std::size_t, 1> schedule_ends{};
    const auto count = construct_schedules(legs,
                                           {convention, convention, calendar},
                                           fixing_calendars(),
                                           schedule,
                                           regular,
                                           schedule_ends);
    REQUIRE(count == 5);

    const std::array observation = {fixing_observation::per_period};
    const std::array lag_days = {2};
    const std::array fixing_convention = {fixing_preceding};
    const std::array in_arrears = {false};
    std::array<sys_days, 8> fixings{};
    std::array<std::size_t, 1> fixing_ends{};
    const auto result =
        derive_fixing_dates(std::span<const sys_days>{schedule}.first(count),
                            schedule_ends,
                            {observation, lag_days, fixing_convention, in_arrears, calendar},
                            fixing_calendars(),
                            fixings.begin(),
                            fixing_ends.begin());

    CHECK(result.date_count == 4);
    CHECK(fixing_ends[0] == 4);
    // 15 January, 15 April, 15 July and 15 October 2026 are business days.
    CHECK(fixings[0] == sys_days{year{2026} / January / 13});
    CHECK(fixings[1] == sys_days{year{2026} / April / 13});
    CHECK(fixings[2] == sys_days{year{2026} / July / 13});
    CHECK(fixings[3] == sys_days{year{2026} / October / 13});
}

TEST_CASE("a batch of term and overnight legs answers as each leg alone", "[fixing_dates]") {
    const std::vector<fixing_leg> legs = {
        {{year{2026} / January / 15, year{2026} / July / 15, year{2027} / January / 15},
         fixing_observation::per_period,
         2,
         fixing_preceding,
         fixing_target},
        {{year{2026} / June / 29, year{2026} / July / 6},
         fixing_observation::daily,
         0,
         fixing_following,
         fixing_government_bond},
        {{year{2026} / April / 7, year{2026} / July / 7},
         fixing_observation::per_period,
         2,
         fixing_preceding,
         fixing_target,
         true},
    };

    const auto together = fixings_of_legs(legs);

    REQUIRE(together.size() == 3);
    for (std::size_t i = 0; i < legs.size(); ++i)
        CHECK(together[i] == fixings_of(legs[i]));
    CHECK(together[0].size() == 2);
    CHECK(together[1].size() == 4);
    CHECK(together[2].size() == 1);
}

TEST_CASE("fixing rules that state no fixing date are refused", "[fixing_dates]") {
    const std::vector<year_month_day> schedule = {year{2026} / January / 15,
                                                  year{2026} / July / 15};

    CHECK_THROWS_AS(
        fixings_of({schedule, fixing_observation::per_period, -1, fixing_preceding, fixing_target}),
        std::invalid_argument);
    CHECK_THROWS_AS(
        fixings_of(
            {schedule, fixing_observation::per_period, 367, fixing_preceding, fixing_target}),
        std::invalid_argument);
    CHECK_THROWS_AS(fixings_of({schedule, fixing_observation::per_period, 2, fixing_preceding, 9}),
                    std::invalid_argument);
    CHECK_THROWS_AS(
        fixings_of(
            {schedule, static_cast<fixing_observation>(9), 2, fixing_preceding, fixing_target}),
        std::invalid_argument);
    CHECK_THROWS_AS(fixings_of({{year{2026} / January / 15},
                                fixing_observation::per_period,
                                2,
                                fixing_preceding,
                                fixing_target}),
                    std::invalid_argument);

    // Saturday 4 and Sunday 5 July 2026 both follow to Monday 6, so the
    // period holds one value date.
    CHECK_THROWS_AS(fixings_of({{year{2026} / July / 4, year{2026} / July / 5},
                                fixing_observation::daily,
                                0,
                                fixing_following,
                                fixing_government_bond}),
                    std::invalid_argument);
}

TEST_CASE("a fixing date before the horizon of its calendar is refused and the horizon is named",
          "[fixing_dates]") {
    try {
        fixings_of({{year{2025} / January / 2, year{2025} / July / 2},
                    fixing_observation::per_period,
                    5,
                    fixing_preceding,
                    fixing_target});
        FAIL("a fixing date was derived before the horizon of its calendar");
    } catch (const horizon_exceeded& e) {
        CHECK(e.horizon() == fixing_horizon);
    }
}
