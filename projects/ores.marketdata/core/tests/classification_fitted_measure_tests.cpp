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
#include "ores.marketdata.core/classification/fitted_measure.hpp"
#include <catch2/catch_test_macros.hpp>
#include <string>
#include <vector>

using ores::marketdata::core::fitted_measure;

TEST_CASE("a_fit_to_risk_neutral_series_alone_is_risk_neutral",
          "[marketdata][classification][measure]") {
    const std::vector<std::string> sources{"risk_neutral", "risk_neutral"};
    CHECK(fitted_measure(sources) == "risk_neutral");
}

TEST_CASE("a_fit_that_read_one_physical_series_is_physical",
          "[marketdata][classification][measure]") {
    const std::vector<std::string> sources{"risk_neutral", "physical", "risk_neutral"};
    CHECK(fitted_measure(sources) == "physical");
}

TEST_CASE("a_fit_to_physical_series_alone_is_physical", "[marketdata][classification][measure]") {
    const std::vector<std::string> sources{"physical"};
    CHECK(fitted_measure(sources) == "physical");
}

TEST_CASE("a_fit_that_read_no_series_is_physical", "[marketdata][classification][measure]") {
    CHECK(fitted_measure({}) == "physical");
}
