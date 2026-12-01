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
#include "ores.marketdata.service/app/feed_health.hpp"
#include <catch2/catch_test_macros.hpp>

using namespace ores::marketdata::service::app;
using namespace std::chrono_literals;

namespace {

const auto watched_from = std::chrono::system_clock::time_point{1000h};

/// @p hours after the watch started.
std::chrono::system_clock::time_point at(std::chrono::milliseconds hours) {
    return watched_from + hours;
}

}

TEST_CASE("an_end_of_day_source_silent_for_five_days_is_not_working", "[app][feed_health]") {
    const auto silent = silence_of("end_of_day", at(1h), watched_from, at(1h + 6 * 24h));

    INFO("held to " << silent.allowed.count() << "ms");
    CHECK(silent.judged);
    CHECK(silent.allowed == 5 * 24h);
    CHECK(silent.silent);
}

TEST_CASE("an_end_of_day_source_within_its_weekend_is_working", "[app][feed_health]") {
    // Thursday's close is still current on Tuesday morning, nearly five days later.
    const auto working = silence_of("end_of_day", at(1h), watched_from, at(1h + 4 * 24h));

    CHECK(working.judged);
    CHECK_FALSE(working.silent);
}

TEST_CASE("a_live_source_silent_for_seconds_is_not_working", "[app][feed_health]") {
    const auto silent = silence_of("real_time", at(1s), watched_from, at(7s));

    CHECK(silent.judged);
    CHECK(silent.allowed == 5s);
    CHECK(silent.silent);
}

TEST_CASE("a_service_that_states_no_cadence_is_not_judged", "[app][feed_health]") {
    const auto reference = silence_of("reference", std::nullopt, watched_from, at(30 * 24h));

    CHECK_FALSE(reference.judged);
    CHECK_FALSE(reference.silent);
}

TEST_CASE("a_source_that_never_sent_is_judged_from_the_start_of_the_watch", "[app][feed_health]") {
    const auto early = silence_of("end_of_day", std::nullopt, watched_from, at(1 * 24h));
    const auto late = silence_of("end_of_day", std::nullopt, watched_from, at(6 * 24h));

    CHECK_FALSE(early.silent);
    CHECK(late.silent);
    CHECK(late.quiet_for == 6 * 24h);
}

TEST_CASE("the_silence_of_a_source_is_how_long_it_has_been_quiet", "[app][feed_health]") {
    const auto silence = silence_of("end_of_day", at(1000h), watched_from, at(1002h));

    CHECK(silence.quiet_for == 2h);
}
