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
#include "ores.trading.core/service/calendar_staleness_service.hpp"
#include <catch2/catch_test_macros.hpp>
#include <chrono>
#include <string>
#include <vector>

namespace {

using ores::refdata::messaging::calendar_days_change;
using ores::trading::domain::generated_schedule;
using ores::trading::service::calendar_clock_allowance;
using ores::trading::service::stale_by_calendar;
using namespace std::chrono;

const system_clock::time_point calendar_staleness_changed_at =
    sys_days{year{2026} / December / 9} + hours{12};

/// A schedule that read @p codes over 2026 to 2060, computed an hour before
/// the change.
generated_schedule calendar_staleness_schedule(std::string codes) {
    generated_schedule schedule;
    schedule.calendar_codes = std::move(codes);
    schedule.horizon_first = year{2026} / January / 1;
    schedule.horizon_last = year{2060} / December / 31;
    schedule.computed_at = calendar_staleness_changed_at - hours{1};
    return schedule;
}

calendar_days_change
calendar_staleness_change(std::string code, year_month_day first, year_month_day last) {
    return {.calendar_code = std::move(code), .first_date = first, .last_date = last};
}

}

TEST_CASE("calendar_change_marks_schedules_that_read_the_calendar_alone_or_joined", "[service]") {
    const std::vector schedules{calendar_staleness_schedule("TARGET"),
                                calendar_staleness_schedule("UK"),
                                calendar_staleness_schedule("TARGET,UK"),
                                calendar_staleness_schedule("TARGETX"),
                                calendar_staleness_schedule("")};
    const std::vector changes{
        calendar_staleness_change("TARGET", year{2031} / July / 1, year{2031} / July / 1)};

    const auto stale = stale_by_calendar(schedules, changes, calendar_staleness_changed_at);

    CHECK(stale == std::vector<std::size_t>{0, 2});
}

TEST_CASE("calendar_change_past_the_horizon_marks_nothing", "[service]") {
    const std::vector schedules{calendar_staleness_schedule("TARGET")};
    const std::vector changes{
        calendar_staleness_change("TARGET", year{2061} / January / 1, year{2061} / December / 31)};

    CHECK(stale_by_calendar(schedules, changes, calendar_staleness_changed_at).empty());
}

TEST_CASE("calendar_change_that_reaches_into_the_horizon_marks", "[service]") {
    const std::vector schedules{calendar_staleness_schedule("TARGET")};
    const std::vector before{
        calendar_staleness_change("TARGET", year{2020} / January / 1, year{2025} / December / 31)};
    const std::vector reaching{
        calendar_staleness_change("TARGET", year{2020} / January / 1, year{2026} / January / 1)};

    CHECK(stale_by_calendar(schedules, before, calendar_staleness_changed_at).empty());
    CHECK(stale_by_calendar(schedules, reaching, calendar_staleness_changed_at).size() == 1);
}

TEST_CASE("calendar_change_leaves_a_stale_schedule_and_one_computed_after_it", "[service]") {
    auto stale_already = calendar_staleness_schedule("TARGET");
    stale_already.is_stale = true;
    auto within_allowance = calendar_staleness_schedule("TARGET");
    within_allowance.computed_at = calendar_staleness_changed_at + calendar_clock_allowance;
    auto after = calendar_staleness_schedule("TARGET");
    after.computed_at = within_allowance.computed_at + seconds{1};
    const std::vector schedules{stale_already, within_allowance, after};
    const std::vector changes{
        calendar_staleness_change("TARGET", year{2031} / July / 1, year{2031} / July / 1)};

    const auto stale = stale_by_calendar(schedules, changes, calendar_staleness_changed_at);

    CHECK(stale == std::vector<std::size_t>{1});
}

TEST_CASE("calendar_change_of_several_calendars_marks_each_schedule_once", "[service]") {
    const std::vector schedules{calendar_staleness_schedule("TARGET,UK"),
                                calendar_staleness_schedule("US")};
    const std::vector changes{
        calendar_staleness_change("UK", year{2030} / January / 1, year{2030} / January / 1),
        calendar_staleness_change("TARGET", year{2031} / July / 1, year{2031} / July / 1),
        calendar_staleness_change("US", year{2070} / January / 1, year{2070} / January / 1)};

    const auto stale = stale_by_calendar(schedules, changes, calendar_staleness_changed_at);

    CHECK(stale == std::vector<std::size_t>{0});
}
