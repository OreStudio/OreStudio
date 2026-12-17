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
#include "ores.platform/time/time_of_day.hpp"
#include "ores.utility/digest/canonical_form.hpp"
#include <catch2/catch_test_macros.hpp>
#include <chrono>

using namespace std::chrono_literals;
using ores::platform::time::time_of_day;
using ores::utility::digest::canonical_value;

/*
 * A canonical form is a hash input, so these bytes are the digests already
 * stored. A change to the platform writers that moves them fails here.
 */
TEST_CASE("canonical_value_writes_a_date_as_the_platform_writer_does", "[digest]") {
    CHECK(canonical_value(std::chrono::year_month_day{2026y / 4 / 8}) == "10:2026-04-08");
    CHECK(canonical_value(std::chrono::year_month_day{987y / 1 / 2}) == "10:0987-01-02");
}

TEST_CASE("canonical_value_writes_a_time_of_day_as_the_platform_writer_does", "[digest]") {
    CHECK(canonical_value(time_of_day(9h, 5min, 7s)) == "8:09:05:07");
}
