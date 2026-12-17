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
#include "ores.analytics.quant/service/quantlib_calendar_rulesets.hpp"
#include "ores.analytics.quant/service/schedule_construction.hpp"
#include <algorithm>
#include <array>
#include <bitset>
#include <catch2/catch_test_macros.hpp>
#include <memory>
#include <span>
#include <stdexcept>
#include <vector>

/*
 * The cases of QuantLib's schedule suite (test-suite/schedule.cpp) that the
 * forward, the backward and the zero rule decide, with the inputs and the
 * expected dates the suite states. Each case names the QuantLib case it is
 * taken from. The cases that an unadjusted convention decides without a
 * calendar are in unadjusted_dates_tests.cpp.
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
using ores::analytics::quant::domain::horizon_exceeded;
using ores::analytics::quant::domain::period_unit;
using ores::analytics::quant::service::adjust_schedule_dates;
using ores::analytics::quant::service::calendar_rule_engine;
using ores::analytics::quant::service::construct_schedules;
using ores::analytics::quant::service::construct_schedules_from_dates;
using ores::analytics::quant::service::contract_schedule_dates;
using ores::analytics::quant::service::generate_schedule_dates;
using ores::analytics::quant::service::no_date;
using ores::analytics::quant::service::quantlib_calendar_rulesets;
using ores::analytics::quant::service::schedule_adjustment_columns;
using ores::analytics::quant::service::schedule_date_bound;
using ores::analytics::quant::service::schedule_rule_columns;
using ores::analytics::quant::service::stated_date_columns;
using ores::analytics::quant::service::truncate_schedules_after;
using ores::analytics::quant::service::truncate_schedules_until;

using namespace std::chrono;

constexpr std::uint32_t schedule_target = 0;
constexpr std::uint32_t schedule_government_bond = 1;
constexpr std::uint32_t schedule_weekends_only = 2;
constexpr std::uint32_t schedule_no_holidays = 3;

constexpr date_horizon schedule_horizon{sys_days{year{1996} / January / 1},
                                        sys_days{year{2026} / December / 31}};

/// TARGET, the United States government bond calendar, a calendar that
/// closes at weekends alone and one that never closes, as masks over the
/// years the cases use.
const std::vector<business_day_mask>& schedule_calendars() {
    static const std::vector<business_day_mask> masks = [] {
        calendar_ruleset never_closes;
        never_closes.weekend_mask = std::bitset<7>{};
        const std::vector<calendar_ruleset> rulesets = {
            quantlib_calendar_rulesets::target(),
            quantlib_calendar_rulesets::united_states_government_bond(),
            quantlib_calendar_rulesets::weekends_only(),
            never_closes,
        };
        const auto holidays =
            calendar_rule_engine::instantiate_holidays_batch(rulesets,
                                                             year_month_day{schedule_horizon.first},
                                                             year_month_day{schedule_horizon.last});

        std::vector<calendar_date_row> rows;
        for (const auto& holiday : holidays)
            rows.push_back({holiday.calendar_index, holiday.date});
        std::vector<std::bitset<7>> weekend_masks;
        for (const auto& ruleset : rulesets)
            weekend_masks.push_back(ruleset.weekend_mask);
        const auto set =
            business_day_calendar_set::from_rows(rows, rulesets.size(), std::move(weekend_masks));

        std::vector<business_day_mask> result;
        for (std::size_t i = 0; i < rulesets.size(); ++i)
            result.push_back(business_day_mask::from_calendar(set, i, schedule_horizon));
        return result;
    }();
    return masks;
}

struct schedule_leg final {
    year_month_day effective;
    year_month_day termination;
    date_period tenor;
    date_generation_rule rule;
    bool end_of_month;
    business_day_convention convention;
    business_day_convention termination_convention;
    std::uint32_t calendar;
    year_month_day first_date{};
    year_month_day next_to_last_date{};
};

struct built_schedule final {
    std::vector<year_month_day> dates;
    /// One flag for each period.
    std::vector<bool> regular;
};

/// The columns of a batch of legs, owned, with views over them.
struct schedule_batch final {
    std::vector<sys_days> effective, termination, first_date, next_to_last_date;
    std::vector<date_period> tenor;
    std::vector<date_generation_rule> rule;
    std::unique_ptr<bool[]> end_of_month;
    std::vector<business_day_convention> convention, termination_convention;
    std::vector<std::uint32_t> calendar;

    explicit schedule_batch(const std::vector<schedule_leg>& legs)
        : end_of_month(std::make_unique<bool[]>(legs.size())) {
        const auto stub = [](year_month_day date) {
            return date == year_month_day{} ? no_date : sys_days{date};
        };
        for (std::size_t i = 0; i < legs.size(); ++i) {
            const auto& leg = legs[i];
            effective.push_back(sys_days{leg.effective});
            termination.push_back(sys_days{leg.termination});
            first_date.push_back(stub(leg.first_date));
            next_to_last_date.push_back(stub(leg.next_to_last_date));
            tenor.push_back(leg.tenor);
            rule.push_back(leg.rule);
            end_of_month[i] = leg.end_of_month;
            convention.push_back(leg.convention);
            termination_convention.push_back(leg.termination_convention);
            calendar.push_back(leg.calendar);
        }
    }

    [[nodiscard]] schedule_rule_columns rules() const {
        return {effective,
                termination,
                tenor,
                rule,
                std::span<const bool>{end_of_month.get(), effective.size()},
                first_date,
                next_to_last_date};
    }

    [[nodiscard]] schedule_adjustment_columns adjustments() const {
        return {convention, termination_convention, calendar};
    }
};

std::vector<built_schedule> schedules_of(const std::vector<schedule_leg>& legs) {
    const schedule_batch batch{legs};
    const auto rules = batch.rules();
    const auto bound = schedule_date_bound(rules);

    std::vector<sys_days> dates(bound);
    const auto regular = std::make_unique<bool[]>(bound);
    std::vector<std::size_t> ends(legs.size());
    const auto count = construct_schedules(rules,
                                           batch.adjustments(),
                                           schedule_calendars(),
                                           dates,
                                           std::span<bool>{regular.get(), bound},
                                           ends);
    REQUIRE(ends.back() == count);

    std::vector<built_schedule> result;
    std::size_t begin = 0;
    for (const auto end : ends) {
        built_schedule schedule;
        for (std::size_t i = begin; i < end; ++i) {
            schedule.dates.emplace_back(dates[i]);
            if (i + 1 < end)
                schedule.regular.push_back(regular[i]);
        }
        result.push_back(std::move(schedule));
        begin = end;
    }
    return result;
}

built_schedule schedule_of(const schedule_leg& leg) {
    return schedules_of({leg}).front();
}

constexpr date_period schedule_months(int n) {
    return {period_unit::month, n};
}

constexpr date_period schedule_years(int n) {
    return {period_unit::year, n};
}

constexpr auto unadjusted = business_day_convention::unadjusted;
constexpr auto following = business_day_convention::following;
constexpr auto modified_following = business_day_convention::modified_following;
constexpr auto preceding = business_day_convention::preceding;
constexpr auto modified_preceding = business_day_convention::modified_preceding;

} // namespace

TEST_CASE("a daily schedule keeps one date for a weekend", "[schedule_construction]") {
    // QuantLib: testDailySchedule. Saturday 21 and Sunday 22 January 2012
    // both roll back to Friday 20, which must appear once.
    const auto schedule = schedule_of({year{2012} / January / 17,
                                       year{2012} / January / 24,
                                       date_period{period_unit::day, 1},
                                       date_generation_rule::backward,
                                       false,
                                       preceding,
                                       preceding,
                                       schedule_target});

    const std::vector<year_month_day> expected = {
        year{2012} / January / 17,
        year{2012} / January / 18,
        year{2012} / January / 19,
        year{2012} / January / 20,
        year{2012} / January / 23,
        year{2012} / January / 24,
    };
    CHECK(schedule.dates == expected);
}

TEST_CASE("month-end dates are adjusted by the convention of the leg", "[schedule_construction]") {
    // QuantLib: testEomAdjustment, its three schedules.
    const auto monthly = [](business_day_convention convention) {
        return schedule_of({year{2024} / February / 29,
                            year{2025} / February / 28,
                            schedule_months(1),
                            date_generation_rule::backward,
                            true,
                            convention,
                            convention,
                            schedule_target})
            .dates;
    };

    const std::vector<year_month_day> month_ends = {
        year{2024} / February / 29,
        year{2024} / March / 31,
        year{2024} / April / 30,
        year{2024} / May / 31,
        year{2024} / June / 30,
        year{2024} / July / 31,
        year{2024} / August / 31,
        year{2024} / September / 30,
        year{2024} / October / 31,
        year{2024} / November / 30,
        year{2024} / December / 31,
        year{2025} / January / 31,
        year{2025} / February / 28,
    };
    CHECK(monthly(unadjusted) == month_ends);

    // Following may leave the month.
    const std::vector<year_month_day> rolled_on = {
        year{2024} / February / 29,
        year{2024} / April / 2,
        year{2024} / April / 30,
        year{2024} / May / 31,
        year{2024} / July / 1,
        year{2024} / July / 31,
        year{2024} / September / 2,
        year{2024} / September / 30,
        year{2024} / October / 31,
        year{2024} / December / 2,
        year{2024} / December / 31,
        year{2025} / January / 31,
        year{2025} / February / 28,
    };
    CHECK(monthly(following) == rolled_on);

    // Modified preceding may not.
    const std::vector<year_month_day> rolled_back = {
        year{2024} / February / 29,
        year{2024} / March / 28,
        year{2024} / April / 30,
        year{2024} / May / 31,
        year{2024} / June / 28,
        year{2024} / July / 31,
        year{2024} / August / 30,
        year{2024} / September / 30,
        year{2024} / October / 31,
        year{2024} / November / 29,
        year{2024} / December / 31,
        year{2025} / January / 31,
        year{2025} / February / 28,
    };
    CHECK(monthly(modified_preceding) == rolled_back);
}

TEST_CASE("the termination date is not moved to a month end", "[schedule_construction]") {
    // QuantLib: testEndDateWithEomAdjustment, which is stated on the Japan
    // calendar. This tree holds no Japan calendar for these years. No date of
    // the case stands within a roll of a Japanese holiday, so a calendar that
    // closes at weekends alone gives the dates the suite expects.
    const auto schedule = schedule_of({year{2009} / September / 30,
                                       year{2012} / June / 15,
                                       schedule_months(6),
                                       date_generation_rule::forward,
                                       true,
                                       modified_following,
                                       modified_following,
                                       schedule_weekends_only});

    const std::vector<year_month_day> expected = {
        year{2009} / September / 30,
        year{2010} / March / 31,
        year{2010} / September / 30,
        year{2011} / March / 31,
        year{2011} / September / 30,
        year{2012} / March / 30,
        year{2012} / June / 15,
    };
    CHECK(schedule.dates == expected);
}

TEST_CASE("a date that month-end adjustment carries past the end is removed",
          "[schedule_construction]") {
    // QuantLib: testDatesPastEndDateWithEomAdjustment. 28 March 2013 is the
    // last TARGET business day of its month, so 28 March 2015 moves to the
    // 31st, past the end date.
    const auto schedule = schedule_of({year{2013} / March / 28,
                                       year{2015} / March / 30,
                                       schedule_years(1),
                                       date_generation_rule::forward,
                                       true,
                                       unadjusted,
                                       unadjusted,
                                       schedule_target});

    const std::vector<year_month_day> expected = {
        year{2013} / March / 28,
        year{2014} / March / 31,
        year{2015} / March / 30,
    };
    CHECK(schedule.dates == expected);
    CHECK(schedule.regular == std::vector<bool>{true, false});
}

TEST_CASE("a date that month-end adjustment carries onto the end is removed",
          "[schedule_construction]") {
    // QuantLib: testDatesSameAsEndDateWithEomAdjustment.
    const auto schedule = schedule_of({year{2013} / March / 28,
                                       year{2015} / March / 31,
                                       schedule_years(1),
                                       date_generation_rule::forward,
                                       true,
                                       unadjusted,
                                       unadjusted,
                                       schedule_target});

    const std::vector<year_month_day> expected = {
        year{2013} / March / 28,
        year{2014} / March / 31,
        year{2015} / March / 31,
    };
    CHECK(schedule.dates == expected);
    CHECK(schedule.regular == std::vector<bool>{true, true});
}

TEST_CASE("an unadjusted end keeps its day beside month-end dates", "[schedule_construction]") {
    // QuantLib: testForwardDatesWithEomAdjustment.
    const std::vector<year_month_day> forward = {
        year{1996} / August / 31,
        year{1997} / February / 28,
        year{1997} / August / 31,
        year{1997} / September / 15,
    };
    CHECK(schedule_of({year{1996} / August / 31,
                       year{1997} / September / 15,
                       schedule_months(6),
                       date_generation_rule::forward,
                       true,
                       unadjusted,
                       unadjusted,
                       schedule_government_bond})
              .dates == forward);

    // QuantLib: testBackwardDatesWithEomAdjustment.
    const std::vector<year_month_day> backward = {
        year{1996} / August / 22,
        year{1996} / August / 31,
        year{1997} / February / 28,
        year{1997} / August / 31,
    };
    CHECK(schedule_of({year{1996} / August / 22,
                       year{1997} / August / 31,
                       schedule_months(6),
                       date_generation_rule::backward,
                       true,
                       unadjusted,
                       unadjusted,
                       schedule_government_bond})
              .dates == backward);
}

TEST_CASE("the effective date is not added twice when a neighbour adjusts onto it",
          "[schedule_construction]") {
    // QuantLib: testDoubleFirstDateWithEomAdjustment. 1 September 1997 is
    // Labor Day, so the termination date rolls on to the 2nd.
    const auto schedule = schedule_of({year{1996} / August / 22,
                                       year{1997} / August / 31,
                                       schedule_months(6),
                                       date_generation_rule::backward,
                                       true,
                                       modified_following,
                                       following,
                                       schedule_government_bond});

    const std::vector<year_month_day> expected = {
        year{1996} / August / 22,
        year{1996} / August / 30,
        year{1997} / February / 28,
        year{1997} / September / 2,
    };
    CHECK(schedule.dates == expected);
}

TEST_CASE("a first date on a month end seeds the month ends that follow",
          "[schedule_construction]") {
    // QuantLib: testFirstDateWithEomAdjustment.
    const auto schedule = schedule_of({year{1996} / August / 10,
                                       year{1998} / August / 10,
                                       schedule_months(6),
                                       date_generation_rule::forward,
                                       true,
                                       modified_following,
                                       modified_following,
                                       schedule_government_bond,
                                       year{1997} / February / 28});

    const std::vector<year_month_day> expected = {
        year{1996} / August / 12,
        year{1997} / February / 28,
        year{1997} / August / 29,
        year{1998} / February / 27,
        year{1998} / August / 10,
    };
    CHECK(schedule.dates == expected);
}

TEST_CASE("a next-to-last date on a month end seeds the month ends before it",
          "[schedule_construction]") {
    // QuantLib: testNextToLastWithEomAdjustment.
    const auto schedule = schedule_of({year{1996} / August / 10,
                                       year{1998} / August / 10,
                                       schedule_months(6),
                                       date_generation_rule::backward,
                                       true,
                                       modified_following,
                                       modified_following,
                                       schedule_government_bond,
                                       {},
                                       year{1998} / February / 28});

    const std::vector<year_month_day> expected = {
        year{1996} / August / 12,
        year{1996} / August / 30,
        year{1997} / February / 28,
        year{1997} / August / 29,
        year{1998} / February / 27,
        year{1998} / August / 10,
    };
    CHECK(schedule.dates == expected);
}

TEST_CASE("the effective date is not moved to a month end", "[schedule_construction]") {
    // QuantLib: testEffectiveDateWithEomAdjustment.
    const auto schedule = schedule_of({year{2023} / January / 16,
                                       year{2023} / March / 16,
                                       schedule_months(1),
                                       date_generation_rule::forward,
                                       true,
                                       unadjusted,
                                       unadjusted,
                                       schedule_no_holidays,
                                       year{2023} / January / 31});

    const std::vector<year_month_day> expected = {
        year{2023} / January / 16,
        year{2023} / January / 31,
        year{2023} / February / 28,
        year{2023} / March / 16,
    };
    CHECK(schedule.dates == expected);
}

TEST_CASE("a tenor of four weeks is built", "[schedule_construction]") {
    // QuantLib: testFourWeeksTenor, which asserts only that no error is
    // raised. Each date is a Wednesday that TARGET keeps open.
    const auto schedule = schedule_of({year{2016} / January / 13,
                                       year{2016} / May / 4,
                                       date_period{period_unit::week, 4},
                                       date_generation_rule::forward,
                                       false,
                                       following,
                                       following,
                                       schedule_target});

    const std::vector<year_month_day> expected = {
        year{2016} / January / 13,
        year{2016} / February / 10,
        year{2016} / March / 9,
        year{2016} / April / 6,
        year{2016} / May / 4,
    };
    CHECK(schedule.dates == expected);
    CHECK(schedule.regular == std::vector<bool>{true, true, true, true});
}

TEST_CASE("a tenor of length zero gives the two end dates", "[schedule_construction]") {
    // QuantLib: testOnceFrequency.
    const auto schedule = schedule_of({year{2016} / January / 13,
                                       year{2019} / January / 13,
                                       date_period{period_unit::year, 0},
                                       date_generation_rule::forward,
                                       false,
                                       unadjusted,
                                       unadjusted,
                                       schedule_no_holidays});

    const std::vector<year_month_day> expected = {year{2016} / January / 13,
                                                  year{2019} / January / 13};
    CHECK(schedule.dates == expected);
}

TEST_CASE("a span shorter than the tenor is built as two dates", "[schedule_construction]") {
    // QuantLib: testShortEomSchedule.
    const auto schedule = schedule_of({year{2019} / February / 21,
                                       year{2019} / February / 28,
                                       schedule_years(1),
                                       date_generation_rule::backward,
                                       true,
                                       modified_following,
                                       modified_following,
                                       schedule_target});

    const std::vector<year_month_day> expected = {year{2019} / February / 21,
                                                  year{2019} / February / 28};
    CHECK(schedule.dates == expected);
}

TEST_CASE("a first period of one tenor is regular in both directions", "[schedule_construction]") {
    // QuantLib: testBackwardRegularFirstPeriodWithFirstDate.
    const auto semiannual = [](year_month_day effective,
                               date_generation_rule rule,
                               year_month_day first_date,
                               year_month_day next_to_last_date = {}) {
        return schedule_of({effective,
                            year{2024} / September / 30,
                            schedule_months(6),
                            rule,
                            true,
                            unadjusted,
                            unadjusted,
                            schedule_no_holidays,
                            first_date,
                            next_to_last_date});
    };

    // 30 September plus six months is 31 March when month ends are kept.
    const auto backward = semiannual(
        year{2017} / September / 30, date_generation_rule::backward, year{2018} / March / 31);
    CHECK(backward.dates[1] == year{2018} / March / 31);
    CHECK(backward.regular.front());

    const auto forward = semiannual(
        year{2017} / September / 30, date_generation_rule::forward, year{2018} / March / 31);
    CHECK(forward.regular.front());
    CHECK(forward.dates == backward.dates);

    const auto irregular = semiannual(
        year{2017} / September / 3, date_generation_rule::backward, year{2018} / March / 31);
    CHECK_FALSE(irregular.regular.front());

    // A next-to-last date off the grid ends an irregular period. It stands
    // between the two ends, so the month-end adjustment moves it as well.
    const auto off_grid = semiannual(
        year{2017} / September / 30, date_generation_rule::forward, {}, year{2024} / March / 15);
    const auto count = off_grid.dates.size();
    REQUIRE(off_grid.dates[count - 2] == year{2024} / March / 31);
    CHECK_FALSE(off_grid.regular[count - 3]);
}

TEST_CASE("generation alone keeps the dates adjustment will hold apart",
          "[schedule_construction]") {
    // The daily case before any date is moved. Sunday 22 January is kept,
    // because it does not adjust to the day Monday 23 does. Saturday 21 and
    // Friday 20 are dropped, because each adjusts to the day Sunday 22 does.
    const schedule_batch batch{{{year{2012} / January / 17,
                                 year{2012} / January / 24,
                                 date_period{period_unit::day, 1},
                                 date_generation_rule::backward,
                                 false,
                                 preceding,
                                 preceding,
                                 schedule_target}}};

    std::array<sys_days, 16> dates{};
    std::array<bool, 16> regular{};
    std::array<std::size_t, 1> ends{};
    const auto result = generate_schedule_dates(batch.rules(),
                                                batch.adjustments(),
                                                schedule_calendars(),
                                                dates.begin(),
                                                regular.begin(),
                                                ends.begin());

    REQUIRE(result.date_count == 6);
    CHECK(ends[0] == 6);
    CHECK(result.dates == dates.begin() + 6);
    CHECK(result.regular == regular.begin() + 6);
    const std::vector<year_month_day> expected = {
        year{2012} / January / 17,
        year{2012} / January / 18,
        year{2012} / January / 19,
        year{2012} / January / 22,
        year{2012} / January / 23,
        year{2012} / January / 24,
    };
    CHECK(std::vector<year_month_day>(dates.begin(), dates.begin() + 6) == expected);
}

TEST_CASE("adjustment alone moves dates and may carry one past its neighbour",
          "[schedule_construction]") {
    // The dates generation yields for the case that ends on 30 March 2015.
    const schedule_batch batch{{{year{2013} / March / 28,
                                 year{2015} / March / 30,
                                 schedule_years(1),
                                 date_generation_rule::forward,
                                 true,
                                 unadjusted,
                                 unadjusted,
                                 schedule_target}}};
    std::array dates = {sys_days{year{2013} / March / 28},
                        sys_days{year{2014} / March / 28},
                        sys_days{year{2015} / March / 28},
                        sys_days{year{2015} / March / 30}};
    const std::array<std::size_t, 1> ends = {4};

    adjust_schedule_dates(batch.rules(), batch.adjustments(), schedule_calendars(), dates, ends);

    CHECK(dates == std::array{sys_days{year{2013} / March / 28},
                              sys_days{year{2014} / March / 31},
                              sys_days{year{2015} / March / 31},
                              sys_days{year{2015} / March / 30}});
}

TEST_CASE("a seed before the last business day of its month keeps its day",
          "[schedule_construction]") {
    // 27 March 2013 is a Wednesday, and Thursday 28 is still open on TARGET.
    const auto schedule = schedule_of({year{2013} / March / 27,
                                       year{2015} / March / 27,
                                       schedule_years(1),
                                       date_generation_rule::forward,
                                       true,
                                       unadjusted,
                                       unadjusted,
                                       schedule_target});

    const std::vector<year_month_day> expected = {
        year{2013} / March / 27,
        year{2014} / March / 27,
        year{2015} / March / 27,
    };
    CHECK(schedule.dates == expected);
}

TEST_CASE("a seed on a Saturday that ends its month keeps month ends", "[schedule_construction]") {
    // 31 August 2024 is a Saturday. It is the last calendar day of its month,
    // which generation asks, and it is after the last business day, which
    // adjustment asks.
    const auto schedule = schedule_of({year{2024} / August / 31,
                                       year{2025} / February / 28,
                                       schedule_months(3),
                                       date_generation_rule::forward,
                                       true,
                                       modified_following,
                                       modified_following,
                                       schedule_target});

    const std::vector<year_month_day> expected = {
        year{2024} / August / 30,
        year{2024} / November / 29,
        year{2025} / February / 28,
    };
    CHECK(schedule.dates == expected);
}

TEST_CASE("contraction alone removes a date at or past an end and closes the columns up",
          "[schedule_construction]") {
    const auto day = [](int d) {
        return sys_days{year{2026} / March / 1} + days{d};
    };

    // Four legs: a next-to-last date past the end, a second date on the
    // start, a leg that needs nothing, and a next-to-last date on the end.
    std::array dates = {day(0),
                        day(10),
                        day(21),
                        day(20),
                        day(5),
                        day(5),
                        day(15),
                        day(25),
                        day(1),
                        day(2),
                        day(3),
                        day(30),
                        day(40),
                        day(40)};
    std::array regular = {
        true, true, false, true, false, true, true, true, true, false, true, true, false, true};
    std::array<std::size_t, 4> ends = {4, 8, 11, 14};

    const auto count = contract_schedule_dates(dates, regular, ends);

    CHECK(count == 11);
    CHECK(ends == std::array<std::size_t, 4>{3, 6, 9, 11});
    const std::array expected = {day(0),
                                 day(10),
                                 day(20),
                                 day(5),
                                 day(15),
                                 day(25),
                                 day(1),
                                 day(2),
                                 day(3),
                                 day(30),
                                 day(40)};
    CHECK(std::equal(expected.begin(), expected.end(), dates.begin()));

    // The last period is regular only when the two dates were one day. The
    // last entry of each leg states nothing.
    CHECK(regular[0]);
    CHECK_FALSE(regular[1]);
    CHECK(regular[3]);
    CHECK(regular[4]);
    CHECK(regular[6]);
    CHECK_FALSE(regular[7]);
    CHECK(regular[9]);
}

TEST_CASE("a second date carried before the start is removed and the first period is irregular",
          "[schedule_construction]") {
    const auto day = [](int d) {
        return sys_days{year{2026} / March / 1} + days{d};
    };
    std::array dates = {day(5), day(4), day(15), day(25)};
    std::array regular = {true, true, true, true};
    std::array<std::size_t, 1> ends = {4};

    const auto count = contract_schedule_dates(dates, regular, ends);

    CHECK(count == 3);
    CHECK(ends[0] == 3);
    CHECK(dates[0] == day(5));
    CHECK(dates[1] == day(15));
    CHECK(dates[2] == day(25));
    CHECK_FALSE(regular[0]);
    CHECK(regular[1]);
}

TEST_CASE("end offsets that do not divide the dates into legs are refused",
          "[schedule_construction]") {
    const schedule_batch batch{{{year{2013} / March / 28,
                                 year{2015} / March / 30,
                                 schedule_years(1),
                                 date_generation_rule::forward,
                                 true,
                                 unadjusted,
                                 unadjusted,
                                 schedule_target}}};
    std::array<sys_days, 4> dates{};
    std::array<bool, 4> regular{};

    std::array<std::size_t, 2> descending = {3, 1};
    CHECK_THROWS_AS(contract_schedule_dates(dates, regular, descending), std::invalid_argument);
    std::array<std::size_t, 1> past_the_dates = {5};
    CHECK_THROWS_AS(contract_schedule_dates(dates, regular, past_the_dates), std::invalid_argument);
    CHECK_THROWS_AS(
        adjust_schedule_dates(
            batch.rules(), batch.adjustments(), schedule_calendars(), dates, past_the_dates),
        std::invalid_argument);
}

TEST_CASE("a schedule that adjustment leaves a single date is refused", "[schedule_construction]") {
    // Saturday 3 January 2026 rolls on to Monday 5, past an unadjusted
    // Sunday 4.
    CHECK_THROWS_AS(schedule_of({year{2026} / January / 3,
                                 year{2026} / January / 4,
                                 schedule_months(1),
                                 date_generation_rule::zero,
                                 false,
                                 following,
                                 unadjusted,
                                 schedule_target}),
                    std::invalid_argument);
}

TEST_CASE("a batch of legs on several calendars answers as each leg alone",
          "[schedule_construction]") {
    const std::vector<schedule_leg> legs = {
        {year{2012} / January / 17,
         year{2012} / January / 24,
         date_period{period_unit::day, 1},
         date_generation_rule::backward,
         false,
         preceding,
         preceding,
         schedule_target},
        {year{2013} / March / 28,
         year{2015} / March / 30,
         schedule_years(1),
         date_generation_rule::forward,
         true,
         unadjusted,
         unadjusted,
         schedule_target},
        {year{1996} / August / 10,
         year{1998} / August / 10,
         schedule_months(6),
         date_generation_rule::backward,
         true,
         modified_following,
         modified_following,
         schedule_government_bond,
         {},
         year{1998} / February / 28},
        {year{2016} / January / 13,
         year{2019} / January / 13,
         schedule_months(6),
         date_generation_rule::zero,
         false,
         following,
         following,
         schedule_weekends_only},
    };

    const auto together = schedules_of(legs);

    REQUIRE(together.size() == legs.size());
    for (std::size_t i = 0; i < legs.size(); ++i) {
        const auto alone = schedule_of(legs[i]);
        CHECK(together[i].dates == alone.dates);
        CHECK(together[i].regular == alone.regular);
    }
    CHECK(together[0].dates.size() == 6);
    CHECK(together[1].dates.size() == 3);
    CHECK(together[2].dates.size() == 6);
    CHECK(together[3].dates.size() == 2);
}

TEST_CASE("the bound on the dates of a batch is never too small", "[schedule_construction]") {
    // Monthly and weekly legs from every day of two months, in both
    // directions, with and without month ends.
    std::vector<schedule_leg> legs;
    for (auto start = sys_days{year{2024} / January / 1}; start <= sys_days{year{2024} / March / 1};
         start += days{1}) {
        for (const auto rule : {date_generation_rule::forward, date_generation_rule::backward}) {
            for (const bool end_of_month : {false, true}) {
                legs.push_back({year_month_day{start},
                                year_month_day{start + days{900}},
                                schedule_months(1),
                                rule,
                                end_of_month,
                                modified_following,
                                modified_following,
                                schedule_target});
                legs.push_back({year_month_day{start},
                                year_month_day{start + days{400}},
                                date_period{period_unit::week, 1},
                                rule,
                                end_of_month,
                                following,
                                following,
                                schedule_government_bond});
            }
        }
    }

    const schedule_batch batch{legs};
    const auto schedules = schedules_of(legs);

    std::size_t total = 0;
    for (std::size_t i = 0; i < legs.size(); ++i) {
        const auto& dates = schedules[i].dates;
        total += dates.size();
        CHECK(std::ranges::is_sorted(dates));
        CHECK(std::ranges::adjacent_find(dates) == dates.end());
    }
    CHECK(total <= schedule_date_bound(batch.rules()));
}

TEST_CASE("a schedule past the horizon of its calendar is refused and the horizon is named",
          "[schedule_construction]") {
    try {
        schedule_of({year{2025} / January / 15,
                     year{2028} / January / 15,
                     schedule_months(6),
                     date_generation_rule::forward,
                     false,
                     modified_following,
                     modified_following,
                     schedule_target});
        FAIL("a schedule was built past the horizon of its calendar");
    } catch (const horizon_exceeded& e) {
        CHECK(e.horizon() == schedule_horizon);
        CHECK(e.date() > schedule_horizon.last);
    }
}

TEST_CASE("columns shorter than the bound, or out of step with the rules, are refused",
          "[schedule_construction]") {
    const schedule_batch batch{{{year{2026} / January / 15,
                                 year{2026} / July / 15,
                                 schedule_months(3),
                                 date_generation_rule::forward,
                                 false,
                                 following,
                                 following,
                                 schedule_target}}};
    std::array<sys_days, 16> dates{};
    std::array<bool, 16> regular{};
    std::array<std::size_t, 1> ends{};

    CHECK_THROWS_AS(construct_schedules(batch.rules(),
                                        batch.adjustments(),
                                        schedule_calendars(),
                                        std::span{dates}.first(2),
                                        regular,
                                        ends),
                    std::length_error);

    const std::array<std::uint32_t, 1> unknown_calendar = {99};
    CHECK_THROWS_AS(
        construct_schedules(batch.rules(),
                            {batch.convention, batch.termination_convention, unknown_calendar},
                            schedule_calendars(),
                            dates,
                            regular,
                            ends),
        std::invalid_argument);

    CHECK_THROWS_AS(construct_schedules(batch.rules(),
                                        {batch.convention, {}, batch.calendar},
                                        schedule_calendars(),
                                        dates,
                                        regular,
                                        ends),
                    std::invalid_argument);
    CHECK(std::ranges::all_of(dates, [](sys_days date) { return date == sys_days{}; }));
}

namespace {

/// The columns of the schedule QuantLib's truncation case starts from, as
/// many times as @p legs. The case states it on Japan; every date it expects
/// is decided by a weekend, so it runs here on the calendar of weekends.
struct schedule_truncation_columns final {
    std::vector<sys_days> dates;
    std::unique_ptr<bool[]> flags;
    std::vector<std::size_t> ends;

    explicit schedule_truncation_columns(std::size_t legs) {
        const std::vector<schedule_leg> stated(
            legs,
            {.effective = year{2009} / September / 30,
             .termination = year{2020} / June / 15,
             .tenor = schedule_months(6),
             .rule = date_generation_rule::forward,
             .end_of_month = true,
             .convention = business_day_convention::modified_following,
             .termination_convention = business_day_convention::modified_following,
             .calendar = schedule_weekends_only});
        const schedule_batch batch{stated};
        const auto bound = schedule_date_bound(batch.rules());
        dates.resize(bound);
        flags = std::make_unique<bool[]>(bound);
        ends.resize(legs);
        dates.resize(construct_schedules(
            batch.rules(), batch.adjustments(), schedule_calendars(), dates, regular(), ends));
    }

    [[nodiscard]] std::span<bool> regular() {
        return {flags.get(), dates.size()};
    }

    /// The dates of one leg.
    [[nodiscard]] std::vector<year_month_day> leg(std::size_t i) const {
        std::vector<year_month_day> result;
        for (auto at = i == 0 ? 0 : ends[i - 1]; at < ends[i]; ++at)
            result.emplace_back(dates[at]);
        return result;
    }

    /// The flags of one leg as QuantLib holds them: one for each period.
    [[nodiscard]] std::vector<bool> periods(std::size_t i) const {
        std::vector<bool> result;
        for (auto at = i == 0 ? 0 : ends[i - 1]; at + 1 < ends[i]; ++at)
            result.push_back(flags[at]);
        return result;
    }
};

}

// QuantLib case 27, testTruncation: until.
TEST_CASE("a schedule is ended at a truncation date", "[schedule_construction]") {
    schedule_truncation_columns columns(2);
    const std::vector<sys_days> truncation = {sys_days{year{2014} / January / 1},
                                              sys_days{year{2013} / September / 30}};

    const auto count =
        truncate_schedules_until(columns.dates, columns.regular(), columns.ends, truncation);

    REQUIRE(columns.ends == std::vector<std::size_t>{10, 19});
    CHECK(count == 19);
    const std::vector<year_month_day> on_a_date = {year{2009} / September / 30,
                                                   year{2010} / March / 31,
                                                   year{2010} / September / 30,
                                                   year{2011} / March / 31,
                                                   year{2011} / September / 30,
                                                   year{2012} / March / 30,
                                                   year{2012} / September / 28,
                                                   year{2013} / March / 29,
                                                   year{2013} / September / 30};
    auto between_dates = on_a_date;
    between_dates.push_back(year{2014} / January / 1);
    CHECK(columns.leg(0) == between_dates);
    CHECK(columns.periods(0) ==
          std::vector<bool>{true, true, true, true, true, true, true, true, false});
    CHECK(columns.leg(1) == on_a_date);
    CHECK(columns.periods(1) == std::vector<bool>{true, true, true, true, true, true, true, true});
}

// QuantLib case 27, testTruncation: after.
TEST_CASE("a schedule is started at a truncation date", "[schedule_construction]") {
    schedule_truncation_columns columns(2);
    const std::vector<sys_days> truncation = {sys_days{year{2014} / January / 1},
                                              sys_days{year{2018} / September / 28}};

    const auto count =
        truncate_schedules_after(columns.dates, columns.regular(), columns.ends, truncation);

    REQUIRE(columns.ends == std::vector<std::size_t>{15, 20});
    CHECK(count == 20);
    const std::vector<year_month_day> on_a_date = {year{2018} / September / 28,
                                                   year{2019} / March / 29,
                                                   year{2019} / September / 30,
                                                   year{2020} / March / 31,
                                                   year{2020} / June / 15};
    const std::vector<year_month_day> between_dates = {year{2014} / January / 1,
                                                       year{2014} / March / 31,
                                                       year{2014} / September / 30,
                                                       year{2015} / March / 31,
                                                       year{2015} / September / 30,
                                                       year{2016} / March / 31,
                                                       year{2016} / September / 30,
                                                       year{2017} / March / 31,
                                                       year{2017} / September / 29,
                                                       year{2018} / March / 30,
                                                       year{2018} / September / 28,
                                                       year{2019} / March / 29,
                                                       year{2019} / September / 30,
                                                       year{2020} / March / 31,
                                                       year{2020} / June / 15};
    CHECK(columns.leg(0) == between_dates);
    // The schedule the case starts from ends on a short period.
    CHECK(
        columns.periods(0) ==
        std::vector<bool>{
            false, true, true, true, true, true, true, true, true, true, true, true, true, false});
    CHECK(columns.leg(1) == on_a_date);
    CHECK(columns.periods(1) == std::vector<bool>{true, true, true, false});
}

TEST_CASE("a truncation date outside a schedule leaves it or is refused",
          "[schedule_construction]") {
    schedule_truncation_columns columns(1);
    const auto whole = columns.leg(0);
    const std::vector<sys_days> before = {sys_days{year{2009} / September / 30}};
    const std::vector<sys_days> after = {sys_days{year{2020} / June / 15}};

    CHECK(truncate_schedules_until(columns.dates, columns.regular(), columns.ends, after) ==
          whole.size());
    CHECK(truncate_schedules_after(columns.dates, columns.regular(), columns.ends, before) ==
          whole.size());
    CHECK(columns.leg(0) == whole);

    CHECK_THROWS_AS(
        truncate_schedules_until(columns.dates, columns.regular(), columns.ends, before),
        std::invalid_argument);
    CHECK_THROWS_AS(truncate_schedules_after(columns.dates, columns.regular(), columns.ends, after),
                    std::invalid_argument);
    CHECK(columns.leg(0) == whole);
}

// QuantLib case 20, testDateConstructor: a schedule with no other
// information keeps its dates.
TEST_CASE("a schedule from dates with no convention keeps its dates", "[schedule_construction]") {
    std::vector<sys_days> dates = {sys_days{year{2015} / May / 16},
                                   sys_days{year{2015} / May / 18},
                                   sys_days{year{2016} / May / 18},
                                   sys_days{year{2017} / December / 31}};
    const auto stated = dates;
    std::vector<std::size_t> ends = {4};
    const std::array convention = {business_day_convention::unadjusted};
    const std::array calendar = {schedule_no_holidays};
    const std::array keep_duplicates = {false};

    const auto count = construct_schedules_from_dates(
        {convention, calendar, keep_duplicates}, schedule_calendars(), dates, ends);

    CHECK(count == 4);
    CHECK(ends == std::vector<std::size_t>{4});
    CHECK(dates == stated);
}

// OREData makeSchedule for a block of dates: adjusted, put in order, and a
// day kept once unless the block keeps duplicates.
TEST_CASE("a schedule from dates is adjusted, ordered and freed of duplicates",
          "[schedule_construction]") {
    const std::vector<sys_days> stated = {sys_days{year{2017} / December / 31},
                                          sys_days{year{2015} / May / 16},
                                          sys_days{year{2016} / May / 18},
                                          sys_days{year{2015} / May / 18}};
    std::vector<sys_days> dates = stated;
    dates.insert(dates.end(), stated.begin(), stated.end());
    std::vector<std::size_t> ends = {4, 8};
    const std::array convention = {business_day_convention::following,
                                   business_day_convention::following};
    const std::array calendar = {schedule_target, schedule_target};
    const std::array keep_duplicates = {false, true};

    const auto count = construct_schedules_from_dates(
        {convention, calendar, keep_duplicates}, schedule_calendars(), dates, ends);

    // Saturday 16 May 2015 rolls onto Monday 18 May, and Sunday 31 December
    // 2017 past New Year's Day onto Tuesday 2 January 2018.
    const sys_days may_2015{year{2015} / May / 18};
    const sys_days may_2016{year{2016} / May / 18};
    const sys_days january_2018{year{2018} / January / 2};
    REQUIRE(count == 7);
    CHECK(ends == std::vector<std::size_t>{3, 7});
    dates.resize(count);
    CHECK(dates ==
          std::vector<sys_days>{
              may_2015, may_2016, january_2018, may_2015, may_2015, may_2016, january_2018});
}

TEST_CASE("a schedule that states no date is refused", "[schedule_construction]") {
    std::vector<sys_days> dates = {sys_days{year{2015} / May / 18}};
    const auto stated = dates;
    std::vector<std::size_t> ends = {1, 1};
    const std::array convention = {business_day_convention::following,
                                   business_day_convention::following};
    const std::array calendar = {schedule_target, schedule_target};
    const std::array keep_duplicates = {false, false};

    CHECK_THROWS_AS(construct_schedules_from_dates(
                        {convention, calendar, keep_duplicates}, schedule_calendars(), dates, ends),
                    std::invalid_argument);
    CHECK(dates == stated);
}

namespace {

/// A monthly leg on TARGET from Monday 20 January 2025 that ends on
/// @p termination, under @p rule.
schedule_leg schedule_wednesday_leg(date_generation_rule rule, year_month_day termination) {
    return {.effective = year{2025} / January / 20,
            .termination = termination,
            .tenor = schedule_months(1),
            .rule = rule,
            .end_of_month = false,
            .convention = business_day_convention::following,
            .termination_convention = business_day_convention::following,
            .calendar = schedule_target};
}

}

// QuantLib's suite has no case for the rules that name a weekday. These
// follow schedule.cpp: the forward generation, then nthWeekday(3, Wednesday)
// on each date between the two ends.
TEST_CASE("a third Wednesday rule moves the dates between the ends", "[schedule_construction]") {
    const auto schedule = schedule_of(
        schedule_wednesday_leg(date_generation_rule::third_wednesday, year{2025} / July / 15));

    CHECK(schedule.dates == std::vector<year_month_day>{year{2025} / January / 20,
                                                        year{2025} / February / 19,
                                                        year{2025} / March / 19,
                                                        year{2025} / April / 16,
                                                        year{2025} / May / 21,
                                                        year{2025} / June / 18,
                                                        year{2025} / July / 15});
    CHECK(schedule.regular == std::vector<bool>{true, true, true, true, true, false});
}

// schedule.cpp: nextWeekday(endOfMonth + 1, Wednesday) - 7.
TEST_CASE("a last Wednesday rule moves the dates between the ends", "[schedule_construction]") {
    const auto schedule = schedule_of(
        schedule_wednesday_leg(date_generation_rule::last_wednesday, year{2025} / July / 15));

    CHECK(schedule.dates == std::vector<year_month_day>{year{2025} / January / 20,
                                                        year{2025} / February / 26,
                                                        year{2025} / March / 26,
                                                        year{2025} / April / 30,
                                                        year{2025} / May / 28,
                                                        year{2025} / June / 25,
                                                        year{2025} / July / 15});
    CHECK(schedule.regular == std::vector<bool>{true, true, true, true, true, false});
}

// The candidate of 20 May is kept beside the end of 21 May and then moved
// onto it, so the contraction removes it.
TEST_CASE("a date that a weekday rule moves onto the end is removed", "[schedule_construction]") {
    const auto schedule = schedule_of(
        schedule_wednesday_leg(date_generation_rule::third_wednesday, year{2025} / May / 21));

    CHECK(schedule.dates == std::vector<year_month_day>{year{2025} / January / 20,
                                                        year{2025} / February / 19,
                                                        year{2025} / March / 19,
                                                        year{2025} / April / 16,
                                                        year{2025} / May / 21});
    CHECK(schedule.regular == std::vector<bool>{true, true, true, true});
}

TEST_CASE("a third Wednesday rule takes a first date that is a third Wednesday",
          "[schedule_construction]") {
    auto leg =
        schedule_wednesday_leg(date_generation_rule::third_wednesday, year{2025} / July / 15);
    leg.first_date = year{2025} / February / 19;

    const auto schedule = schedule_of(leg);

    CHECK(schedule.dates == std::vector<year_month_day>{year{2025} / January / 20,
                                                        year{2025} / February / 19,
                                                        year{2025} / March / 19,
                                                        year{2025} / April / 16,
                                                        year{2025} / May / 21,
                                                        year{2025} / June / 18,
                                                        year{2025} / July / 15});
    CHECK(schedule.regular == std::vector<bool>{false, true, true, true, true, false});

    leg.first_date = year{2025} / February / 20;
    CHECK_THROWS_AS(schedule_of(leg), std::invalid_argument);
}

TEST_CASE("a rule that names a weekday refuses what QuantLib refuses", "[schedule_construction]") {
    auto month_end =
        schedule_wednesday_leg(date_generation_rule::third_wednesday, year{2025} / July / 15);
    month_end.end_of_month = true;
    CHECK_THROWS_AS(schedule_of(month_end), std::invalid_argument);

    auto first =
        schedule_wednesday_leg(date_generation_rule::last_wednesday, year{2025} / July / 15);
    first.first_date = year{2025} / February / 26;
    CHECK_THROWS_AS(schedule_of(first), std::invalid_argument);

    auto next_to_last =
        schedule_wednesday_leg(date_generation_rule::last_wednesday, year{2025} / July / 15);
    next_to_last.next_to_last_date = year{2025} / June / 25;
    CHECK_THROWS_AS(schedule_of(next_to_last), std::invalid_argument);

    // Four weekly candidates of February would move to one Wednesday.
    auto weekly =
        schedule_wednesday_leg(date_generation_rule::third_wednesday, year{2025} / July / 15);
    weekly.tenor = {period_unit::week, 1};
    CHECK_THROWS_AS(schedule_of(weekly), std::invalid_argument);

    auto not_a_wednesday =
        schedule_wednesday_leg(date_generation_rule::third_wednesday, year{2025} / July / 15);
    not_a_wednesday.next_to_last_date = year{2025} / June / 19;
    CHECK_THROWS_AS(schedule_of(not_a_wednesday), std::invalid_argument);
}

// The scalar function of calendar_arithmetic is the oracle of the batch form.
TEST_CASE("a weekday rule agrees with the scalar weekday function over ten years",
          "[schedule_construction]") {
    auto third =
        schedule_wednesday_leg(date_generation_rule::third_wednesday, year{2025} / January / 10);
    auto last =
        schedule_wednesday_leg(date_generation_rule::last_wednesday, year{2025} / January / 10);
    third.effective = year{2015} / January / 20;
    last.effective = year{2015} / January / 20;
    third.calendar = schedule_no_holidays;
    last.calendar = schedule_no_holidays;

    const auto schedules = schedules_of({third, last});

    REQUIRE(schedules[0].dates.size() == 121);
    REQUIRE(schedules[1].dates.size() == 121);
    for (std::size_t i = 1; i + 1 < 121; ++i) {
        const auto on_third = schedules[0].dates[i];
        CHECK(on_third == ores::analytics::quant::service::calendar_arithmetic::nth_weekday(
                              3, std::chrono::Wednesday, on_third.month(), on_third.year()));

        const sys_days on_last{schedules[1].dates[i]};
        CHECK(std::chrono::weekday{on_last} == std::chrono::Wednesday);
        CHECK(year_month_day{on_last + std::chrono::days{7}}.month() !=
              schedules[1].dates[i].month());
        CHECK(year_month_day{on_last}.month() == year_month_day{sys_days{third.effective}}.month() +
                                                     std::chrono::months{static_cast<int>(i)});
    }
}
