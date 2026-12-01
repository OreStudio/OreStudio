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
 * FOR A PARTICULAR PURPOSE. See the GNU General Public License for more details.
 *
 * You should have received a copy of the GNU General Public License along with
 * this program; if not, write to the Free Software Foundation, Inc., 51
 * Franklin Street, Fifth Floor, Boston, MA 02110-1301, USA.
 *
 */
#include "ores.platform/concurrency/backoff.hpp"
#include <catch2/catch_test_macros.hpp>
#include <chrono>

using namespace std::chrono;
using ores::platform::concurrency::exponential_backoff;

TEST_CASE("a_backoff_doubles_its_wait_and_stops_at_its_ceiling", "[concurrency][backoff]") {
    const exponential_backoff backoff{milliseconds{5000}, minutes{15}};

    // No failure waits nothing: an operation that has not failed is not delayed.
    CHECK(backoff.after(0) == milliseconds{0});
    CHECK(backoff.after(1) == milliseconds{5000});
    CHECK(backoff.after(2) == milliseconds{10000});
    CHECK(backoff.after(3) == milliseconds{20000});

    // The wait stops at the ceiling, however long the failure lasts.
    CHECK(backoff.after(9) == minutes{15});
    CHECK(backoff.after(1000) == minutes{15});
}

TEST_CASE("a_backoff_ceiling_below_its_first_wait_is_the_first_wait", "[concurrency][backoff]") {
    // A caller that sets a ceiling under the first wait still gets a bounded, ordered wait
    // rather than a ceiling that the first failure exceeds.
    const exponential_backoff backoff{minutes{1}, seconds{1}};

    CHECK(backoff.ceiling() == minutes{1});
    CHECK(backoff.after(1) == minutes{1});
    CHECK(backoff.after(4) == minutes{1});
}
