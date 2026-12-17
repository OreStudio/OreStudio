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
#include "ores.marketdata.core/service/fixing_fallback.hpp"
#include <algorithm>
#include <catch2/catch_test_macros.hpp>
#include <string>
#include <vector>

namespace {

using namespace std::chrono;
using ores::marketdata::service::fill_fixing_gaps;
using ores::ore::market::fixing;

fixing at(year_month_day day, std::string value, std::string index = "GBP-SONIA") {
    fixing f;
    f.date = day;
    f.index_name = index;
    f.qualifier = index;
    f.value = std::move(value);
    return f;
}

std::string value_on(const std::vector<fixing>& fixings,
                     year_month_day day,
                     const std::string& index = "GBP-SONIA") {
    const auto found = std::ranges::find_if(
        fixings, [&](const fixing& f) { return f.date == day && f.index_name == index; });
    return found == fixings.end() ? std::string{} : found->value;
}

}

TEST_CASE("a_missing_fixing_of_the_day_before_takes_the_last_one", "[fixing_fallback]") {
    std::vector<fixing> fixings{at(2026y / December / 10, "0.0390"),
                                at(2026y / December / 11, "0.0391")};
    const auto fills = fill_fixing_gaps(fixings, 2026y / December / 15);

    CHECK(value_on(fixings, 2026y / December / 14) == "0.0391");
    CHECK(value_on(fixings, 2026y / December / 12).empty());
    CHECK(value_on(fixings, 2026y / December / 13).empty());
    CHECK(value_on(fixings, 2026y / December / 15).empty());
    REQUIRE(fills.size() == 1);
    CHECK(fills[0].index_name == "GBP-SONIA");
    CHECK(fills[0].count == 1);
    CHECK(fills[0].first == 2026y / December / 14);
    CHECK(fills[0].last == 2026y / December / 14);
    CHECK(fixings.size() == 3);
}

TEST_CASE("a_hole_inside_the_history_takes_the_fixing_before_it", "[fixing_fallback]") {
    std::vector<fixing> fixings{at(2026y / August / 20, "0.0450", "CLP-CAMARA"),
                                at(2026y / August / 24, "0.0452", "CLP-CAMARA"),
                                at(2026y / December / 14, "0.0440", "CLP-CAMARA")};
    fill_fixing_gaps(fixings, 2026y / December / 15);

    CHECK(value_on(fixings, 2026y / August / 21, "CLP-CAMARA") == "0.0450");
    CHECK(value_on(fixings, 2026y / August / 25, "CLP-CAMARA") == "0.0452");
}

TEST_CASE("a_gap_longer_than_the_lag_stays_a_gap", "[fixing_fallback]") {
    std::vector<fixing> fixings{at(2026y / December / 1, "0.0380")};
    const auto fills = fill_fixing_gaps(fixings, 2026y / December / 15);

    CHECK(value_on(fixings, 2026y / December / 8) == "0.0380");
    CHECK(value_on(fixings, 2026y / December / 9).empty());
    CHECK(value_on(fixings, 2026y / December / 14).empty());
    REQUIRE(fills.size() == 1);
    CHECK(fills[0].count == 5);
    CHECK(fills[0].last == 2026y / December / 8);
}

TEST_CASE("no_fixing_is_invented_before_the_first_or_a_year_back", "[fixing_fallback]") {
    std::vector<fixing> fixings{at(2025y / March / 2, "0.0100"),
                                at(2025y / March / 9, "0.0101"),
                                at(2026y / December / 11, "0.0391")};
    fill_fixing_gaps(fixings, 2026y / December / 15);

    CHECK(value_on(fixings, 2025y / March / 1).empty());
    CHECK(value_on(fixings, 2025y / March / 3).empty());
    CHECK(value_on(fixings, 2026y / December / 14) == "0.0391");
}

TEST_CASE("each_index_is_filled_from_its_own_fixings", "[fixing_fallback]") {
    std::vector<fixing> fixings{at(2026y / December / 11, "0.0391"),
                                at(2026y / December / 14, "0.0047", "JPY-TONAR"),
                                at(2026y / December / 10, "0.0046", "JPY-TONAR")};
    const auto fills = fill_fixing_gaps(fixings, 2026y / December / 15);

    CHECK(value_on(fixings, 2026y / December / 14) == "0.0391");
    CHECK(value_on(fixings, 2026y / December / 11, "JPY-TONAR") == "0.0046");
    CHECK(value_on(fixings, 2026y / December / 14, "JPY-TONAR") == "0.0047");
    CHECK(fills.size() == 2);
}
