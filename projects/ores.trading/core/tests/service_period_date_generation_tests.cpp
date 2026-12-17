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
#include "ores.trading.core/service/bus_business_days.hpp"
#include "ores.trading.core/service/period_date_generation.hpp"
#include <catch2/catch_test_macros.hpp>
#include <chrono>
#include <cstdint>
#include <string>
#include <vector>

namespace {

using ores::analytics::quant::domain::business_day_mask;
using ores::analytics::quant::domain::date_horizon;
using ores::trading::domain::instrument_schedule;
using ores::trading::service::business_day_port;
using ores::trading::service::generate_period_dates;
using namespace std::chrono;

constexpr date_horizon period_date_horizon{sys_days{year{2024} / January / 1},
                                           sys_days{year{2060} / December / 31}};

/// A calendar that closes at weekends alone, over the test horizon.
business_day_mask period_date_weekday_calendar(date_horizon horizon) {
    const auto day_count = horizon.day_count();
    std::vector<std::uint64_t> words((day_count + 63) / 64, 0);
    for (std::size_t bit = 0; bit < day_count; ++bit) {
        const weekday week_day{horizon.first + days{static_cast<std::int64_t>(bit)}};
        if (week_day != Saturday && week_day != Sunday)
            words[bit / 64] |= std::uint64_t{1} << (bit % 64);
    }
    return business_day_mask::from_words(horizon, std::move(words));
}

/// A port that knows the calendar WEEKDAYS and no other, and records what it
/// was asked.
struct period_date_calendars final : business_day_port {
    mutable std::vector<std::vector<std::string>> asked;
    mutable std::string token;
    bool answers_short = false;
    date_horizon horizon = period_date_horizon;

    [[nodiscard]] std::vector<answer> of(std::span<const std::string> expressions,
                                         std::string_view actor_token) const override {
        asked.emplace_back(expressions.begin(), expressions.end());
        token = actor_token;
        std::vector<answer> answers;
        for (const auto& expression : expressions) {
            if (expression == "WEEKDAYS")
                answers.emplace_back(period_date_weekday_calendar(horizon));
            else
                answers.emplace_back(
                    std::unexpected{"calendar '" + expression + "' has no materialised days"});
        }
        if (answers_short)
            answers.pop_back();
        return answers;
    }
};

instrument_schedule period_date_row(year_month_day start,
                                    year_month_day end,
                                    const std::string& tenor,
                                    const std::string& calendar = "WEEKDAYS") {
    instrument_schedule row;
    row.schedule_kind = "rules";
    row.start_date = start;
    row.end_date = end;
    row.tenor = tenor;
    row.calendar = calendar;
    row.convention = "F";
    return row;
}

/// Starts and ends on a Saturday, so both ends move to the Monday.
instrument_schedule period_date_quarterly_row() {
    return period_date_row(year{2026} / February / 14, year{2026} / November / 14, "3M");
}

instrument_schedule period_date_annual_row() {
    return period_date_row(year{2027} / January / 15, year{2029} / January / 15, "1Y");
}

} // namespace

TEST_CASE("period_dates_are_generated_for_a_batch_in_the_order_given", "[service]") {
    const period_date_calendars calendars;
    const std::vector rows{period_date_quarterly_row(), period_date_annual_row()};

    const auto generated = generate_period_dates(rows, calendars, "token");

    CHECK(generated.refusals.empty());
    REQUIRE(generated.source == std::vector<std::size_t>{0, 1});
    REQUIRE(generated.ends == std::vector<std::size_t>{4, 7});
    CHECK(generated.dates == std::vector<sys_days>{
                                 sys_days{year{2026} / February / 16},
                                 sys_days{year{2026} / May / 14},
                                 sys_days{year{2026} / August / 14},
                                 sys_days{year{2026} / November / 16},
                                 sys_days{year{2027} / January / 15},
                                 sys_days{year{2028} / January / 17},
                                 sys_days{year{2029} / January / 15},
                             });
    CHECK(generated.horizon == std::vector<date_horizon>{period_date_horizon, period_date_horizon});
    for (const auto period : {0, 1, 2, 4, 5})
        CHECK(generated.regular[period]);
}

TEST_CASE("period_dates_ask_for_each_calendar_once_as_the_caller", "[service]") {
    const period_date_calendars calendars;
    const std::vector rows{
        period_date_quarterly_row(),
        period_date_row(year{2027} / January / 15, year{2028} / January / 15, "6M", "UK"),
        period_date_annual_row()};

    const auto generated = generate_period_dates(rows, calendars, "the caller");

    REQUIRE(calendars.asked.size() == 1);
    CHECK(calendars.asked.front() == std::vector<std::string>{"WEEKDAYS", "UK"});
    CHECK(calendars.token == "the caller");
    CHECK(generated.source == std::vector<std::size_t>{0, 2});
}

TEST_CASE("period_dates_refuse_a_leg_whose_calendar_has_no_answer", "[service]") {
    const period_date_calendars calendars;
    const std::vector rows{
        period_date_row(year{2027} / January / 15, year{2028} / January / 15, "6M", "UK"),
        period_date_quarterly_row()};

    const auto generated = generate_period_dates(rows, calendars, "");

    REQUIRE(generated.refusals.size() == 1);
    CHECK(generated.refusals[0].row == 0);
    CHECK(generated.refusals[0].reason.find("'UK'") != std::string::npos);
    REQUIRE(generated.source == std::vector<std::size_t>{1});
    CHECK(generated.ends == std::vector<std::size_t>{4});
    CHECK(generated.dates.front() == sys_days{year{2026} / February / 16});
}

TEST_CASE("period_dates_refuse_a_leg_past_the_horizon_and_name_the_horizon", "[service]") {
    const period_date_calendars calendars;
    const std::vector rows{
        period_date_row(year{2023} / June / 15, year{2025} / June / 15, "6M"),
        period_date_quarterly_row(),
        period_date_row(year{2055} / June / 15, year{2065} / June / 15, "1Y"),
    };

    const auto generated = generate_period_dates(rows, calendars, "");

    REQUIRE(generated.refusals.size() == 2);
    CHECK(generated.refusals[0].row == 0);
    CHECK(generated.refusals[0].reason.find("2024-01-01") != std::string::npos);
    CHECK(generated.refusals[0].reason.find("2060-12-31") != std::string::npos);
    CHECK(generated.refusals[0].reason.find("2023-06-15") != std::string::npos);
    CHECK(generated.refusals[1].row == 2);
    CHECK(generated.refusals[1].reason.find("2065-06-15") != std::string::npos);
    CHECK(generated.source == std::vector<std::size_t>{1});
}

TEST_CASE("period_dates_refuse_the_leg_the_engine_refuses_and_generate_the_rest", "[service]") {
    const period_date_calendars calendars;
    auto outside = period_date_annual_row();
    outside.first_date = year{2030} / January / 15;
    const std::vector rows{period_date_quarterly_row(), outside, period_date_annual_row()};

    const auto generated = generate_period_dates(rows, calendars, "");

    REQUIRE(generated.refusals.size() == 1);
    CHECK(generated.refusals[0].row == 1);
    CHECK_FALSE(generated.refusals[0].reason.empty());
    REQUIRE(generated.source == std::vector<std::size_t>{0, 2});
    REQUIRE(generated.ends == std::vector<std::size_t>{4, 7});
    CHECK(generated.dates[3] == sys_days{year{2026} / November / 16});
    CHECK(generated.dates[4] == sys_days{year{2027} / January / 15});
    CHECK(generated.dates[6] == sys_days{year{2029} / January / 15});
    CHECK(generated.horizon.size() == 2);
}

TEST_CASE("period_dates_report_refusals_in_the_order_of_the_stated_schedules", "[service]") {
    const period_date_calendars calendars;
    auto credit = period_date_annual_row();
    credit.rule = "CDS2015";
    const std::vector rows{
        period_date_row(year{2027} / January / 15, year{2028} / January / 15, "6M", "UK"),
        period_date_quarterly_row(),
        credit,
    };

    const auto generated = generate_period_dates(rows, calendars, "");

    REQUIRE(generated.refusals.size() == 2);
    CHECK(generated.refusals[0].row == 0);
    CHECK(generated.refusals[1].row == 2);
    CHECK(generated.refusals[1].reason.find("CDS2015") != std::string::npos);
}

TEST_CASE("period_dates_refuse_every_leg_when_the_calendars_are_answered_short", "[service]") {
    period_date_calendars calendars;
    calendars.answers_short = true;
    const std::vector rows{period_date_quarterly_row(), period_date_annual_row()};

    const auto generated = generate_period_dates(rows, calendars, "");

    CHECK(generated.source.empty());
    CHECK(generated.dates.empty());
    REQUIRE(generated.refusals.size() == 2);
    CHECK(generated.refusals[0].reason.find("could not be read") != std::string::npos);
}

TEST_CASE("period_dates_of_no_schedule_are_none", "[service]") {
    const period_date_calendars calendars;

    const auto generated =
        generate_period_dates(std::span<const instrument_schedule>{}, calendars, "");

    CHECK(generated.source.empty());
    CHECK(generated.refusals.empty());
    CHECK(calendars.asked.empty());
}

TEST_CASE("business_day_answer_of_refdata_becomes_a_calendar", "[service]") {
    ores::refdata::messaging::business_day_calendar answer;
    answer.expression = "TARGET";
    answer.resolved = true;
    answer.horizon_first = year{2026} / January / 5;
    answer.horizon_last = year{2026} / January / 11;
    answer.words = {0b0011111};
    answer.calendar_codes = {"TARGET"};

    const auto calendar = ores::trading::service::calendar_of(answer);

    REQUIRE(calendar.has_value());
    CHECK(calendar->days.horizon().first == sys_days{year{2026} / January / 5});
    CHECK(calendar->days.is_business_day(sys_days{year{2026} / January / 9}));
    CHECK_FALSE(calendar->days.is_business_day(sys_days{year{2026} / January / 10}));
    CHECK(calendar->codes == std::vector<std::string>{"TARGET"});
}

TEST_CASE("business_day_answer_with_no_calendar_carries_its_reason", "[service]") {
    ores::refdata::messaging::business_day_calendar answer;
    answer.expression = "UK";
    answer.resolved = false;
    answer.reason = "calendar 'UK' has no materialised days";

    const auto calendar = ores::trading::service::calendar_of(answer);

    REQUIRE_FALSE(calendar.has_value());
    CHECK(calendar.error() == answer.reason);
}

TEST_CASE("business_day_answer_that_does_not_fit_its_horizon_is_no_calendar", "[service]") {
    ores::refdata::messaging::business_day_calendar answer;
    answer.expression = "TARGET";
    answer.resolved = true;
    answer.horizon_first = year{2026} / January / 5;
    answer.horizon_last = year{2026} / January / 11;
    answer.words = {0b0011111, 0};

    const auto calendar = ores::trading::service::calendar_of(answer);

    REQUIRE_FALSE(calendar.has_value());
    CHECK(calendar.error().find("'TARGET'") != std::string::npos);
}

TEST_CASE("period_dates_refuse_a_leg_whose_adjusted_end_leaves_the_horizon", "[service]") {
    period_date_calendars calendars;
    calendars.horizon = {sys_days{year{2024} / January / 1}, sys_days{year{2026} / November / 14}};
    const std::vector rows{
        period_date_quarterly_row(),
        period_date_row(year{2025} / January / 15, year{2026} / January / 15, "6M")};

    const auto generated = generate_period_dates(rows, calendars, "");

    REQUIRE(generated.refusals.size() == 1);
    CHECK(generated.refusals[0].row == 0);
    CHECK_FALSE(generated.refusals[0].reason.empty());
    REQUIRE(generated.source == std::vector<std::size_t>{1});
    CHECK(generated.dates.size() == 3);
}
