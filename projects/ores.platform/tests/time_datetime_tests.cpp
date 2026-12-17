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
#include "c_runtime_environment.hpp"
#include "ores.platform/time/datetime.hpp"
#include "ores.platform/time/time_utils.hpp"
#include <catch2/catch_test_macros.hpp>
#include <ctime>
#include <stdexcept>
#include <string>
#include <vector>

namespace tests = ores::platform::tests;

namespace {

using ores::platform::time::datetime;
using ores::platform::time::time_utils;

/**
 * @brief Builds a UTC time_point from explicit calendar fields.
 *
 * Uses time_utils::to_time_point_utc (timegm) so the result is always the
 * correct UTC instant regardless of the process timezone.
 */
std::chrono::system_clock::time_point
make_utc(int year, int mon, int mday, int hour, int min, int sec) {
    std::tm tm = {};
    tm.tm_year = year - 1900;
    tm.tm_mon = mon - 1;
    tm.tm_mday = mday;
    tm.tm_hour = hour;
    tm.tm_min = min;
    tm.tm_sec = sec;
    return time_utils::to_time_point_utc(tm);
}

}

TEST_CASE("to_iso8601_utc_known_fixed_point", "[time][datetime]") {
    const auto tp = make_utc(2026, 1, 15, 14, 30, 0);
    CHECK(datetime::to_iso8601_utc(tp) == "2026-01-15T14:30:00.000000Z");
}

TEST_CASE("to_iso8601_utc_dst_edge_point", "[time][datetime]") {
    const auto tp = make_utc(2026, 3, 29, 1, 0, 0);
    CHECK(datetime::to_iso8601_utc(tp) == "2026-03-29T01:00:00.000000Z");
}

TEST_CASE("to_iso8601_utc_midnight", "[time][datetime]") {
    const auto tp = make_utc(2026, 12, 31, 0, 0, 0);
    CHECK(datetime::to_iso8601_utc(tp) == "2026-12-31T00:00:00.000000Z");
}

TEST_CASE("from_iso8601_utc_accepts_T_separator", "[time][datetime]") {
    const auto expected = make_utc(2026, 4, 8, 10, 30, 0);
    CHECK(datetime::from_iso8601_utc("2026-04-08T10:30:00Z") == expected);
}

TEST_CASE("from_iso8601_utc_refuses_the_space_separator", "[time][datetime]") {
    CHECK_THROWS_AS(datetime::from_iso8601_utc("2026-04-08 10:30:00Z"), std::invalid_argument);
    CHECK_THROWS_AS(datetime::from_iso8601_utc("2026-04-08 10:30:00+00"), std::invalid_argument);
}

TEST_CASE("from_iso8601_utc_refuses_text_outside_the_wire_shape", "[time][datetime]") {
    CHECK_THROWS_AS(datetime::from_iso8601_utc("2026-04-08T10:30:00xyZ"), std::invalid_argument);
    CHECK_THROWS_AS(datetime::from_iso8601_utc("2026-4-8T1:2:3Z"), std::invalid_argument);
    CHECK_THROWS_AS(datetime::from_iso8601_utc("2026-04-08T10:30:00.1234567Z"),
                    std::invalid_argument);
    CHECK_THROWS_AS(datetime::from_iso8601_utc("2026-04-08T10:30:00 +00"), std::invalid_argument);
    CHECK_THROWS_AS(datetime::from_iso8601_utc("2026-04-08T10:30:00Z "), std::invalid_argument);
    CHECK(datetime::from_iso8601_utc("2026-04-08T10:30:00.1Z") ==
          make_utc(2026, 4, 8, 10, 30, 0) + std::chrono::microseconds{100000});
}

TEST_CASE("from_db_string_refuses_text_outside_the_column_shape", "[time][datetime]") {
    CHECK_THROWS_AS(datetime::from_db_string("2026-04-08 10:30:00xy+00"), std::invalid_argument);
    CHECK_THROWS_AS(datetime::from_db_string("2026-4-8 1:2:3+00"), std::invalid_argument);
    CHECK(datetime::from_db_string("2026-04-08 10:30:00 +00") == make_utc(2026, 4, 8, 10, 30, 0));
}

TEST_CASE("from_iso8601_utc_accepts_plus_00_00_suffix", "[time][datetime]") {
    const auto expected = make_utc(2026, 4, 8, 10, 30, 0);
    CHECK(datetime::from_iso8601_utc("2026-04-08T10:30:00+00:00") == expected);
}

TEST_CASE("from_iso8601_utc_accepts_plus_00_suffix", "[time][datetime]") {
    const auto expected = make_utc(2026, 4, 8, 10, 30, 0);
    CHECK(datetime::from_iso8601_utc("2026-04-08T10:30:00+00") == expected);
}

TEST_CASE("from_db_string_reads_the_text_a_postgres_column_returns", "[time][datetime]") {
    const auto expected = make_utc(2026, 4, 8, 10, 30, 45) + std::chrono::microseconds{652076};
    CHECK(datetime::from_db_string("2026-04-08 10:30:45.652076+00") == expected);
    CHECK(datetime::from_db_string("2026-04-08 10:30:45.652076+00:00") == expected);
}

TEST_CASE("to_iso8601_utc_from_iso8601_utc_round_trip", "[time][datetime]") {
    const auto original = make_utc(2026, 4, 8, 10, 30, 45);
    const auto serialised = datetime::to_iso8601_utc(original);
    CHECK(serialised == "2026-04-08T10:30:45.000000Z");
    CHECK(datetime::from_iso8601_utc(serialised) == original);
}

TEST_CASE("from_iso8601_utc_throws_on_missing_designator", "[time][datetime]") {
    CHECK_THROWS_AS(datetime::from_iso8601_utc("2026-04-08T10:30:00"), std::invalid_argument);
}

TEST_CASE("from_iso8601_utc_throws_on_non_utc_positive_offset", "[time][datetime]") {
    CHECK_THROWS_AS(datetime::from_iso8601_utc("2026-04-08T11:30:00+01"), std::invalid_argument);
}

TEST_CASE("from_iso8601_utc_throws_on_non_utc_negative_offset", "[time][datetime]") {
    CHECK_THROWS_AS(datetime::from_iso8601_utc("2026-04-08T05:30:00-05:00"), std::invalid_argument);
}

TEST_CASE("from_iso8601_utc_throws_on_empty_string", "[time][datetime]") {
    CHECK_THROWS_AS(datetime::from_iso8601_utc(""), std::invalid_argument);
}

TEST_CASE("from_iso8601_utc_throws_on_malformed_string", "[time][datetime]") {
    CHECK_THROWS_AS(datetime::from_iso8601_utc("not-a-dateZ"), std::invalid_argument);
}

TEST_CASE("to_db_string_known_fixed_point", "[time][datetime]") {
    const auto tp = make_utc(2026, 1, 15, 14, 30, 0);
    CHECK(datetime::to_db_string(tp) == "2026-01-15T14:30:00.000000");
}

TEST_CASE("to_db_string_has_no_timezone_suffix", "[time][datetime]") {
    const auto tp = make_utc(2026, 4, 8, 10, 30, 45);
    const auto s = datetime::to_db_string(tp);
    CHECK(s == "2026-04-08T10:30:45.000000");
    CHECK(s.size() == 26);
}

TEST_CASE("to_db_string_is_utc_regardless_of_host_timezone", "[time][datetime]") {
    const auto tp = make_utc(2026, 3, 29, 1, 0, 0);
    CHECK(datetime::to_db_string(tp) == "2026-03-29T01:00:00.000000");
}

TEST_CASE("to_iso8601_date_formats_calendar_date", "[time][datetime]") {
    const std::chrono::year_month_day date{
        std::chrono::year{2026}, std::chrono::month{4}, std::chrono::day{8}};
    CHECK(datetime::to_iso8601_date(date) == "2026-04-08");
}

TEST_CASE("to_iso8601_date_pads_single_digit_fields", "[time][datetime]") {
    const std::chrono::year_month_day date{
        std::chrono::year{2026}, std::chrono::month{1}, std::chrono::day{5}};
    CHECK(datetime::to_iso8601_date(date) == "2026-01-05");
}

TEST_CASE("from_iso8601_date_parses_calendar_date", "[time][datetime]") {
    const std::chrono::year_month_day expected{
        std::chrono::year{2026}, std::chrono::month{4}, std::chrono::day{8}};
    CHECK(datetime::from_iso8601_date("2026-04-08") == expected);
}

TEST_CASE("from_iso8601_date_to_iso8601_date_round_trip", "[time][datetime]") {
    const std::chrono::year_month_day original{
        std::chrono::year{2026}, std::chrono::month{2}, std::chrono::day{28}};
    CHECK(datetime::from_iso8601_date(datetime::to_iso8601_date(original)) == original);
}

TEST_CASE("from_iso8601_date_parses_the_basic_format", "[time][datetime]") {
    const std::chrono::year_month_day expected{
        std::chrono::year{2024}, std::chrono::month{9}, std::chrono::day{20}};
    CHECK(datetime::from_iso8601_date("20240920") == expected);
}

TEST_CASE("from_iso8601_date_rejects_impossible_calendar_date", "[time][datetime]") {
    CHECK_THROWS_AS(datetime::from_iso8601_date("2024-02-30"), std::invalid_argument);
}

TEST_CASE("from_iso8601_date_rejects_an_impossible_basic_date", "[time][datetime]") {
    CHECK_THROWS_AS(datetime::from_iso8601_date("20240230"), std::invalid_argument);
}

TEST_CASE("from_iso8601_date_rejects_non_date_string", "[time][datetime]") {
    CHECK_THROWS_AS(datetime::from_iso8601_date("not-a-date"), std::invalid_argument);
}

TEST_CASE("to_local_display_string_uses_given_format", "[time][datetime]") {
    const auto tp = make_utc(2026, 1, 15, 14, 30, 0);
    CHECK(datetime::to_local_display_string(tp, "%Y/%m/%d") == "2026/01/15");
}

TEST_CASE("to_local_display_string_default_format_is_fixed_width", "[time][datetime]") {
    const auto tp = make_utc(2026, 1, 15, 14, 30, 0);
    const auto s = datetime::to_local_display_string(tp);
    CHECK(s.size() == 19);
    CHECK(s[4] == '-');
    CHECK(s[7] == '-');
    CHECK(s[10] == ' ');
    CHECK(s[13] == ':');
    CHECK(s[16] == ':');
}

TEST_CASE("k_timestamp_format_is_the_local_display_format", "[time][datetime]") {
    CHECK(std::string(ores::platform::time::k_timestamp_format) == "%Y-%m-%d %H:%M:%S");
}

TEST_CASE("from_db_string_reads_what_to_db_string_writes", "[time][datetime]") {
    const auto tp = make_utc(2026, 9, 27, 12, 15, 14);
    CHECK(datetime::from_db_string(datetime::to_db_string(tp)) == tp);
}

TEST_CASE("from_db_string_accepts_the_relaxed_and_the_iso_separator", "[time][datetime]") {
    const auto expected = make_utc(2026, 4, 8, 10, 30, 0);
    CHECK(datetime::from_db_string("2026-04-08 10:30:00") == expected);
    CHECK(datetime::from_db_string("2026-04-08T10:30:00") == expected);
}

TEST_CASE("from_db_string_tolerates_a_designator", "[time][datetime]") {
    const auto expected = make_utc(2026, 4, 8, 10, 30, 0);
    CHECK(datetime::from_db_string("2026-04-08 10:30:00Z") == expected);
    CHECK(datetime::from_db_string("2026-04-08T10:30:00+00:00") == expected);
}

TEST_CASE("from_iso8601_utc_still_refuses_the_designatorless_form", "[time][datetime]") {
    // The database form is not the wire form, and the reader that requires a
    // designator must keep requiring it: that check is what stops an ambiguous
    // local time being read as UTC.
    CHECK_THROWS_AS(datetime::from_iso8601_utc("2026-04-08T10:30:00"), std::invalid_argument);
}

TEST_CASE("from_utc_format_reads_a_month_name_as_a_utc_instant", "[time][datetime]") {
    const auto tp = datetime::from_utc_format("2026-Oct-11 16:52:50", "%Y-%b-%d %H:%M:%S");
    CHECK(tp == make_utc(2026, 10, 11, 16, 52, 50));
    CHECK(datetime::to_iso8601_utc(tp) == "2026-10-11T16:52:50.000000Z");
}

TEST_CASE("from_utc_format_refuses_text_that_does_not_match_the_format", "[time][datetime]") {
    CHECK_THROWS_AS(datetime::from_utc_format("11/10/2026", "%Y-%b-%d %H:%M:%S"),
                    std::invalid_argument);
    CHECK_THROWS_AS(datetime::from_utc_format("", "%Y-%b-%d %H:%M:%S"), std::invalid_argument);
}

TEST_CASE("to_iso8601_utc_writes_the_microsecond", "[time][datetime]") {
    const auto tp = make_utc(2026, 4, 8, 10, 30, 45) + std::chrono::microseconds{652076};
    CHECK(datetime::to_iso8601_utc(tp) == "2026-04-08T10:30:45.652076Z");
}

TEST_CASE("a_microsecond_survives_the_round_trip", "[time][datetime]") {
    const auto original = make_utc(2026, 4, 8, 10, 30, 45) + std::chrono::microseconds{1};
    const auto serialised = datetime::to_iso8601_utc(original);
    CHECK(serialised == "2026-04-08T10:30:45.000001Z");
    CHECK(datetime::from_iso8601_utc(serialised) == original);
}

TEST_CASE("a_microsecond_survives_the_db_string_round_trip", "[time][datetime]") {
    const auto original = make_utc(2026, 4, 8, 10, 30, 45) + std::chrono::microseconds{999999};
    const auto serialised = datetime::to_db_string(original);
    CHECK(serialised == "2026-04-08T10:30:45.999999");
    CHECK(datetime::from_db_string(serialised) == original);
}

TEST_CASE("from_iso8601_utc_reads_fewer_than_six_digits", "[time][datetime]") {
    const auto expected = make_utc(2026, 4, 8, 10, 30, 45) + std::chrono::microseconds{500000};
    CHECK(datetime::from_iso8601_utc("2026-04-08T10:30:45.5Z") == expected);
}

TEST_CASE("from_iso8601_utc_reads_postgres_fraction_with_offset", "[time][datetime]") {
    const auto expected = make_utc(2026, 4, 8, 10, 30, 45) + std::chrono::microseconds{652076};
    CHECK(datetime::from_iso8601_utc("2026-04-08T10:30:45.652076+00") == expected);
    CHECK(datetime::from_iso8601_utc("2026-04-08T10:30:45.652076+00:00") == expected);
}

TEST_CASE("from_iso8601_utc_keeps_the_second_when_no_fraction_is_stated", "[time][datetime]") {
    // PostgreSQL states no fraction when the microsecond is zero.
    const auto expected = make_utc(2026, 4, 8, 10, 30, 45);
    CHECK(datetime::from_db_string("2026-04-08 10:30:45+00") == expected);
}

TEST_CASE("from_iso8601_utc_refuses_a_malformed_fraction", "[time][datetime]") {
    CHECK_THROWS_AS(datetime::from_iso8601_utc("2026-04-08T10:30:45.Z"), std::invalid_argument);
    CHECK_THROWS_AS(datetime::from_iso8601_utc("2026-04-08T10:30:45.12xZ"), std::invalid_argument);
}

TEST_CASE("to_iso8601_utc_writes_the_same_bytes_whatever_the_process_timezone",
          "[time][datetime]") {
    // The server's convention, not a second one: an instant must cross the
    // wire as the same bytes whether the process reading it runs in UTC or in
    // a zone with a positive or negative offset. Every writer in the system
    // goes through this function, so pinning it here covers them all.
    const auto instant = make_utc(2026, 10, 17, 13, 0, 9) + std::chrono::microseconds{512000};
    constexpr auto expected = "2026-10-17T13:00:09.512000Z";

    const auto original = tests::c_runtime_environment_variable("TZ");
    const std::string saved = original.value_or("");

    for (const char* zone : {"UTC", "Europe/London", "America/New_York"}) {
        tests::c_runtime_set_environment_variable("TZ", zone);
        tests::c_runtime_reload_environment_clock();
        CHECK(datetime::to_iso8601_utc(instant) == expected);
        CHECK(datetime::from_iso8601_utc(expected) == instant);
    }

    if (original)
        tests::c_runtime_set_environment_variable("TZ", saved);
    else
        tests::c_runtime_unset_environment_variable("TZ");
    tests::c_runtime_reload_environment_clock();
}
