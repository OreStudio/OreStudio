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
#include "ores.analytics.quant/domain/date_convention.hpp"
#include "ores.analytics.quant/service/calendar_arithmetic.hpp"
#include "ores.analytics.quant/service/unadjusted_dates.hpp"
#include <algorithm>
#include <array>
#include <catch2/catch_test_macros.hpp>
#include <iterator>
#include <vector>

/*
 * The dates below are the ones QuantLib's schedule suite expects
 * (test-suite/schedule.cpp) for the cases whose answer generation alone
 * decides: an unadjusted convention on a calendar with no holidays. Each case names
 * the QuantLib case it is taken from. Where a QuantLib case goes on to adjust
 * or to contract, the dates here are the ones its generation phase yields,
 * and the case says so.
 */

namespace {

using ores::analytics::quant::domain::date_generation_rule;
using ores::analytics::quant::domain::date_period;
using ores::analytics::quant::domain::period_unit;
using ores::analytics::quant::service::calendar_arithmetic;
using ores::analytics::quant::service::generate_unadjusted_dates;
using ores::analytics::quant::service::no_date;
using ores::analytics::quant::service::schedule_date_bound;
using ores::analytics::quant::service::schedule_rule_columns;

using namespace std::chrono;

struct one_leg final {
    year_month_day effective;
    year_month_day termination;
    date_period tenor;
    date_generation_rule rule;
    bool end_of_month;
    year_month_day first_date{};
    year_month_day next_to_last_date{};
};

std::vector<year_month_day> unadjusted_dates_of(const one_leg& leg) {
    const std::array effective = {sys_days{leg.effective}};
    const std::array termination = {sys_days{leg.termination}};
    const std::array tenor = {leg.tenor};
    const std::array rule = {leg.rule};
    const std::array end_of_month = {leg.end_of_month};

    const std::array first_date = {leg.first_date == year_month_day{} ? no_date :
                                                                        sys_days{leg.first_date}};
    const std::array next_to_last_date = {
        leg.next_to_last_date == year_month_day{} ? no_date : sys_days{leg.next_to_last_date}};
    const schedule_rule_columns legs{
        effective, termination, tenor, rule, end_of_month, first_date, next_to_last_date};

    // The caller owns the storage and sizes it from the bound.
    std::vector<sys_days> dates(schedule_date_bound(legs));
    std::array<std::size_t, 1> ends{};
    const auto result = generate_unadjusted_dates(legs, dates.begin(), ends.begin());
    REQUIRE(result.date_count <= dates.size());
    REQUIRE(ends[0] == result.date_count);
    dates.resize(result.date_count);

    return {dates.begin(), dates.end()};
}

constexpr date_period months_of(int n) {
    return {period_unit::month, n};
}

constexpr date_period years_of(int n) {
    return {period_unit::year, n};
}

} // namespace

TEST_CASE("a forward leg that begins at a month end stays at month ends and stubs last",
          "[unadjusted_dates]") {
    // QuantLib: testForwardDatesWithEomAdjustment.
    const auto dates = unadjusted_dates_of({year{1996} / August / 31,
                                            year{1997} / September / 15,
                                            months_of(6),
                                            date_generation_rule::forward,
                                            true});

    const std::vector<year_month_day> expected = {
        year{1996} / August / 31,
        year{1997} / February / 28,
        year{1997} / August / 31,
        year{1997} / September / 15,
    };
    CHECK(dates == expected);
}

TEST_CASE("a backward leg that ends at a month end stays at month ends and stubs first",
          "[unadjusted_dates]") {
    // QuantLib: testBackwardDatesWithEomAdjustment.
    const auto dates = unadjusted_dates_of({year{1996} / August / 22,
                                            year{1997} / August / 31,
                                            months_of(6),
                                            date_generation_rule::backward,
                                            true});

    const std::vector<year_month_day> expected = {
        year{1996} / August / 22,
        year{1996} / August / 31,
        year{1997} / February / 28,
        year{1997} / August / 31,
    };
    CHECK(dates == expected);
}

TEST_CASE("a monthly backward leg from a leap day ends each month on its last day",
          "[unadjusted_dates]") {
    // QuantLib: testEomAdjustment, the unadjusted schedule.
    const auto dates = unadjusted_dates_of({year{2024} / February / 29,
                                            year{2025} / February / 28,
                                            months_of(1),
                                            date_generation_rule::backward,
                                            true});

    const std::vector<year_month_day> expected = {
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
    CHECK(dates == expected);
}

TEST_CASE("a seed that is not a last calendar day keeps its day of the month",
          "[unadjusted_dates]") {
    // QuantLib: testDatesPastEndDateWithEomAdjustment. 28 March 2013 is the
    // last TARGET business day of its month and not its last calendar day, so
    // generation leaves the 28th alone. QuantLib moves it to the month end
    // later, when it adjusts, and then contracts the result to three dates.
    const auto dates = unadjusted_dates_of({year{2013} / March / 28,
                                            year{2015} / March / 30,
                                            years_of(1),
                                            date_generation_rule::forward,
                                            true});

    const std::vector<year_month_day> expected = {
        year{2013} / March / 28,
        year{2014} / March / 28,
        year{2015} / March / 28,
        year{2015} / March / 30,
    };
    CHECK(dates == expected);
}

TEST_CASE("each date is counted from the seed, so a 31st returns to the 31st",
          "[unadjusted_dates]") {
    const auto dates = unadjusted_dates_of({year{2026} / January / 31,
                                            year{2026} / May / 31,
                                            months_of(1),
                                            date_generation_rule::forward,
                                            false});

    const std::vector<year_month_day> expected = {
        year{2026} / January / 31,
        year{2026} / February / 28,
        year{2026} / March / 31,
        year{2026} / April / 30,
        year{2026} / May / 31,
    };
    CHECK(dates == expected);
}

TEST_CASE("a span the tenor divides has no stub in either direction", "[unadjusted_dates]") {
    const std::vector<year_month_day> expected = {
        year{2026} / March / 15,
        year{2027} / March / 15,
        year{2028} / March / 15,
        year{2029} / March / 15,
    };

    for (const auto rule : {date_generation_rule::forward, date_generation_rule::backward}) {
        const auto dates = unadjusted_dates_of(
            {year{2026} / March / 15, year{2029} / March / 15, years_of(1), rule, false});
        CHECK(dates == expected);
    }
}

TEST_CASE("a span shorter than the tenor is the two end dates", "[unadjusted_dates]") {
    // QuantLib: testShortEomSchedule.
    const auto dates = unadjusted_dates_of({year{2019} / February / 21,
                                            year{2019} / February / 28,
                                            years_of(1),
                                            date_generation_rule::backward,
                                            true});

    const std::vector<year_month_day> expected = {year{2019} / February / 21,
                                                  year{2019} / February / 28};
    CHECK(dates == expected);
}

TEST_CASE("a zero rule and a tenor of length zero are the two end dates", "[unadjusted_dates]") {
    // QuantLib: testOnceFrequency.
    const std::vector<year_month_day> expected = {year{2016} / January / 13,
                                                  year{2019} / January / 13};

    CHECK(unadjusted_dates_of({year{2016} / January / 13,
                               year{2019} / January / 13,
                               months_of(6),
                               date_generation_rule::zero,
                               false}) == expected);
    CHECK(unadjusted_dates_of({year{2016} / January / 13,
                               year{2019} / January / 13,
                               date_period{period_unit::year, 0},
                               date_generation_rule::forward,
                               false}) == expected);
}

TEST_CASE("a tenor in weeks counts calendar days and ignores the month-end flag",
          "[unadjusted_dates]") {
    // QuantLib: testFourWeeksTenor, which asserts only that the schedule is
    // built. Sixteen weeks divide into four periods of four.
    const auto dates = unadjusted_dates_of({year{2016} / January / 13,
                                            year{2016} / May / 4,
                                            date_period{period_unit::week, 4},
                                            date_generation_rule::forward,
                                            true});

    const std::vector<year_month_day> expected = {
        year{2016} / January / 13,
        year{2016} / February / 10,
        year{2016} / March / 9,
        year{2016} / April / 6,
        year{2016} / May / 4,
    };
    CHECK(dates == expected);
}

TEST_CASE("every interior date is the seed moved by a whole number of tenors",
          "[unadjusted_dates]") {
    // The single-date add_period is the oracle: forty years of quarters from
    // each day of a leap-year January and February, in both directions.
    std::size_t disagreements = 0;
    for (auto start = sys_days{year{2024} / January / 1}; start <= sys_days{year{2024} / March / 1};
         start += days{1}) {
        const year_month_day effective{start};
        const auto termination = calendar_arithmetic::add_period(effective, years_of(40));

        const auto forward = unadjusted_dates_of(
            {effective, termination, months_of(3), date_generation_rule::forward, false});
        for (std::size_t i = 0; i + 1 < forward.size(); ++i) {
            if (forward[i] !=
                calendar_arithmetic::add_period(effective, months_of(3 * static_cast<int>(i))))
                ++disagreements;
        }

        const auto backward = unadjusted_dates_of(
            {effective, termination, months_of(3), date_generation_rule::backward, false});
        for (std::size_t i = 1; i < backward.size(); ++i) {
            const auto back = static_cast<int>(backward.size() - 1 - i);
            if (backward[i] != calendar_arithmetic::add_period(termination, months_of(-3 * back)))
                ++disagreements;
        }
        CHECK(forward.front() == effective);
        CHECK(forward.back() == termination);
        CHECK(backward.front() == effective);
        CHECK(backward.back() == termination);
    }
    CHECK(disagreements == 0);
}

TEST_CASE("a stated first date is kept and seeds a forward leg", "[unadjusted_dates]") {
    // QuantLib: testEffectiveDateWithEomAdjustment. The first date is a month
    // end, so the dates after it are month ends; the effective date is not.
    const auto dates = unadjusted_dates_of({year{2023} / January / 16,
                                            year{2023} / March / 16,
                                            months_of(1),
                                            date_generation_rule::forward,
                                            true,
                                            year{2023} / January / 31});

    const std::vector<year_month_day> expected = {
        year{2023} / January / 16,
        year{2023} / January / 31,
        year{2023} / February / 28,
        year{2023} / March / 16,
    };
    CHECK(dates == expected);
}

TEST_CASE("a stated next-to-last date is kept and seeds a backward leg", "[unadjusted_dates]") {
    // QuantLib: testNextToLastWithEomAdjustment, before any date is adjusted.
    const auto dates = unadjusted_dates_of({year{1996} / August / 10,
                                            year{1998} / August / 10,
                                            months_of(6),
                                            date_generation_rule::backward,
                                            true,
                                            {},
                                            year{1998} / February / 28});

    const std::vector<year_month_day> expected = {
        year{1996} / August / 10,
        year{1996} / August / 31,
        year{1997} / February / 28,
        year{1997} / August / 31,
        year{1998} / February / 28,
        year{1998} / August / 10,
    };
    CHECK(dates == expected);
}

TEST_CASE("a stub on the end it stands beside adds no date", "[unadjusted_dates]") {
    // QuantLib: testFirstDateOnMaturity and testNextToLastDateOnStart.
    const std::vector<year_month_day> expected = {year{2016} / September / 20,
                                                  year{2016} / December / 20};

    for (const auto rule : {date_generation_rule::forward, date_generation_rule::backward}) {
        CHECK(unadjusted_dates_of({year{2016} / September / 20,
                                   year{2016} / December / 20,
                                   months_of(3),
                                   rule,
                                   false,
                                   year{2016} / December / 20}) == expected);
        CHECK(unadjusted_dates_of({year{2016} / September / 20,
                                   year{2016} / December / 20,
                                   months_of(3),
                                   rule,
                                   false,
                                   {},
                                   year{2016} / September / 20}) == expected);
    }
}

TEST_CASE("a backward leg with a first date still starts at its effective date",
          "[unadjusted_dates]") {
    // QuantLib: testScheduleAlwaysHasAStartDate, its three schedules.
    const auto with_first_date = unadjusted_dates_of({year{2017} / January / 10,
                                                      year{2026} / February / 28,
                                                      months_of(6),
                                                      date_generation_rule::backward,
                                                      false,
                                                      year{2017} / August / 31});
    CHECK(with_first_date.front() == year{2017} / January / 10);
    CHECK(with_first_date[1] == year{2017} / August / 31);

    CHECK(unadjusted_dates_of({year{2017} / January / 10,
                               year{2026} / February / 28,
                               months_of(6),
                               date_generation_rule::backward,
                               false})
              .front() == year{2017} / January / 10);
    CHECK(unadjusted_dates_of({year{2017} / August / 31,
                               year{2026} / February / 28,
                               months_of(6),
                               date_generation_rule::backward,
                               false})
              .front() == year{2017} / August / 31);
}

TEST_CASE("a stub outside its leg, or on a zero rule, is refused", "[unadjusted_dates]") {
    const auto with_stubs = [](year_month_day first_date,
                               year_month_day next_to_last_date,
                               date_generation_rule rule = date_generation_rule::forward) {
        return unadjusted_dates_of({year{2026} / January / 15,
                                    year{2027} / January / 15,
                                    months_of(3),
                                    rule,
                                    false,
                                    first_date,
                                    next_to_last_date});
    };

    CHECK_THROWS_AS(with_stubs(year{2026} / January / 14, {}), std::invalid_argument);
    CHECK_THROWS_AS(with_stubs(year{2027} / January / 16, {}), std::invalid_argument);
    CHECK_THROWS_AS(with_stubs({}, year{2026} / January / 14), std::invalid_argument);
    CHECK_THROWS_AS(with_stubs({}, year{2027} / January / 16), std::invalid_argument);
    CHECK_THROWS_AS(with_stubs(year{2026} / March / 1, {}, date_generation_rule::zero),
                    std::invalid_argument);
    CHECK_THROWS_AS(with_stubs({}, year{2026} / March / 1, date_generation_rule::zero),
                    std::invalid_argument);
}

TEST_CASE("a batch answers in flat columns, one end offset per leg", "[unadjusted_dates]") {
    const std::array effective = {sys_days{year{2026} / January / 15},
                                  sys_days{year{2026} / January / 31},
                                  sys_days{year{2026} / March / 10}};
    const std::array termination = {sys_days{year{2026} / July / 15},
                                    sys_days{year{2026} / April / 30},
                                    sys_days{year{2026} / September / 30}};
    const std::array tenor = {months_of(3), months_of(1), months_of(6)};
    const std::array rule = {date_generation_rule::forward,
                             date_generation_rule::forward,
                             date_generation_rule::backward};
    const std::array end_of_month = {false, true, false};

    // The caller owns the storage; the algorithm writes into it and reports
    // where it stopped.
    std::array<sys_days, 16> dates{};
    std::array<std::size_t, 3> ends{};
    const auto result = generate_unadjusted_dates(
        {effective, termination, tenor, rule, end_of_month}, dates.begin(), ends.begin());

    CHECK(ends == std::array<std::size_t, 3>{3, 7, 10});
    CHECK(result.date_count == 10);
    CHECK(result.dates == dates.begin() + 10);
    CHECK(result.ends == ends.end());

    const std::vector<year_month_day> expected = {
        year{2026} / January / 15,
        year{2026} / April / 15,
        year{2026} / July / 15,

        year{2026} / January / 31,
        year{2026} / February / 28,
        year{2026} / March / 31,
        year{2026} / April / 30,

        year{2026} / March / 10,
        year{2026} / March / 30,
        year{2026} / September / 30,
    };
    const std::vector<year_month_day> actual(dates.begin(), dates.begin() + 10);
    CHECK(actual == expected);
}

TEST_CASE("rules that state no schedule are refused and the leg is named", "[unadjusted_dates]") {
    const auto generate =
        [](year_month_day effective, year_month_day termination, date_period tenor) {
            return unadjusted_dates_of(
                {effective, termination, tenor, date_generation_rule::forward, false});
        };

    CHECK_THROWS_AS(generate(year{2026} / May / 1, year{2026} / May / 1, months_of(1)),
                    std::invalid_argument);
    CHECK_THROWS_AS(generate(year{2026} / May / 2, year{2026} / May / 1, months_of(1)),
                    std::invalid_argument);
    CHECK_THROWS_AS(generate(year{2026} / May / 1, year{2027} / May / 1, months_of(-1)),
                    std::invalid_argument);
    CHECK_THROWS_AS(generate(year{2026} / May / 1, year{2027} / May / 1, date_period{}),
                    std::invalid_argument);

    const std::array effective = {sys_days{year{2026} / January / 15},
                                  sys_days{year{2026} / June / 1}};
    const std::array termination = {sys_days{year{2026} / July / 15},
                                    sys_days{year{2026} / May / 1}};
    const std::array tenor = {months_of(3), months_of(3)};
    const std::array rule = {date_generation_rule::forward, date_generation_rule::forward};
    const std::array end_of_month = {false, false};
    std::vector<sys_days> dates(16, no_date);
    std::vector<std::size_t> ends(2, 0);

    try {
        generate_unadjusted_dates(
            {effective, termination, tenor, rule, end_of_month}, dates.begin(), ends.begin());
        FAIL("a leg that ends before it starts was generated");
    } catch (const std::invalid_argument& e) {
        CHECK(std::string{e.what()} ==
              "Schedule rules of leg 1: the effective date is not before the termination date");
    }

    // The first leg is sound, and still nothing is written: every leg is
    // checked before any date leaves.
    CHECK(std::ranges::all_of(dates, [](sys_days date) { return date == no_date; }));
    CHECK(ends == std::vector<std::size_t>{0, 0});

    CHECK_THROWS_AS(generate(year{2026} / May / 1, year{2027} / May / 1, months_of(100'001)),
                    std::invalid_argument);
    CHECK_THROWS_AS(unadjusted_dates_of({year{2026} / May / 1,
                                         year{2027} / May / 1,
                                         months_of(1),
                                         static_cast<date_generation_rule>(9),
                                         false}),
                    std::invalid_argument);

    const std::array one_tenor = {months_of(3)};
    CHECK_THROWS_AS(
        generate_unadjusted_dates(
            {effective, termination, one_tenor, rule, end_of_month}, dates.begin(), ends.begin()),
        std::invalid_argument);
}
