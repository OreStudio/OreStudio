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
#include "ores.marketdata.service/app/fx_vol_surface_publication_kind.hpp"
#include "ores.marketdata.service/app/ir_vol_surface_publication_kind.hpp"
#include <catch2/catch_test_macros.hpp>

namespace {

using ores::marketdata::domain::fx_vol_surface_calibration;
using ores::marketdata::domain::ir_vol_surface_calibration;
using ores::marketdata::service::app::blocking_failure_of;
using ores::marketdata::service::app::ir_vol_blocking_failure_of;

fx_vol_surface_calibration calibrated(std::string violations) {
    fx_vol_surface_calibration out;
    out.converged = true;
    out.violations = std::move(violations);
    return out;
}

}

TEST_CASE("a calibration with no arbitrage may be published", "[app][fx_vol_surface_publish]") {
    CHECK(!blocking_failure_of(calibrated("[]")));
}

TEST_CASE("a pillar beyond the tolerance is the decider's to weigh, not a refusal",
          "[app][fx_vol_surface_publish]") {
    auto calibration = calibrated("[]");
    calibration.pillars_beyond_tolerance = 3;
    calibration.max_abs_error = 0.05;
    CHECK(!blocking_failure_of(calibration));
}

TEST_CASE("a calibration with arbitrage is refused under any rule, naming each condition",
          "[app][fx_vol_surface_publish]") {
    const auto failure = blocking_failure_of(
        calibrated(R"([{"kind":"butterfly","expiry":"3M","description":"g < 0"},)"
                   R"({"kind":"calendar","expiry":"1Y","description":"total variance falls"}])"));
    REQUIRE(failure);
    CHECK(failure->find("2 arbitrage condition(s)") != std::string::npos);
    CHECK(failure->find("butterfly at 3M") != std::string::npos);
    CHECK(failure->find("calendar at 1Y") != std::string::npos);
}

TEST_CASE("a calibration whose checks cannot be read is refused", "[app][fx_vol_surface_publish]") {
    CHECK(blocking_failure_of(calibrated("not json")));
    CHECK(blocking_failure_of(calibrated("")));
}

TEST_CASE("an interest rate calendar fall is the decider's to weigh, a butterfly is refused",
          "[app][ir_vol_surface_publish]") {
    // A swaption tenor's expiries are options on different forward swaps, so the kind declares
    // no calendar link and a falling total variance there is soft.
    ir_vol_surface_calibration calendar;
    calendar.violations =
        R"([{"kind":"calendar","expiry":"5Y","term":"10Y","strike_level":"","description":"total variance falls"}])";
    CHECK(!ir_vol_blocking_failure_of(calendar));

    ir_vol_surface_calibration both;
    both.violations =
        R"([{"kind":"calendar","expiry":"5Y","term":"10Y","strike_level":"","description":"total variance falls"},)"
        R"({"kind":"butterfly","expiry":"3M","term":"5Y","strike_level":"","description":"density negative"}])";
    const auto failure = ir_vol_blocking_failure_of(both);
    REQUIRE(failure);
    CHECK(failure->find("1 arbitrage condition(s)") != std::string::npos);
    CHECK(failure->find("butterfly at 3M 5Y") != std::string::npos);
    CHECK(failure->find("calendar") == std::string::npos);
}
