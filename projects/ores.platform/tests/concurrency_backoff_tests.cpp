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

namespace {

using namespace std::chrono_literals;

namespace concurrency = ores::platform::concurrency;

}

TEST_CASE("a_backoff_doubles_its_wait_and_stops_at_its_ceiling", "[concurrency][backoff]") {
    const concurrency::exponential_backoff backoff{5s, 15min};

    // No failure waits nothing: an operation that has not failed is not delayed.
    CHECK(backoff.after(0) == 0ms);
    CHECK(backoff.after(1) == 5s);
    CHECK(backoff.after(2) == 10s);
    CHECK(backoff.after(3) == 20s);

    // The wait stops at the ceiling, however long the failure lasts.
    CHECK(backoff.after(9) == 15min);
    CHECK(backoff.after(1000) == 15min);
}

TEST_CASE("a_backoff_ceiling_below_its_first_wait_is_the_first_wait", "[concurrency][backoff]") {
    // A caller that sets a ceiling under the first wait still gets a bounded, ordered wait
    // rather than a ceiling that the first failure exceeds.
    const concurrency::exponential_backoff backoff{1min, 1s};

    CHECK(backoff.after(1) == 1min);
    CHECK(backoff.after(4) == 1min);
}
