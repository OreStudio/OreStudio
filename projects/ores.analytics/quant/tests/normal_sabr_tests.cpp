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
#include "ores.analytics.quant/math/normal_sabr.hpp"
#include <array>
#include <catch2/catch_approx.hpp>
#include <catch2/catch_test_macros.hpp>
#include <cmath>

using namespace ores::analytics::quant::math;

namespace {

constexpr std::array<double, 5> sabr_ladder{-2.0, -1.0, 0.0, 1.0, 2.0};

/// Hagan et al. (2002), beta = 0, from alpha and a money strike, written apart from the module.
double hagan_normal_vol(
    double alpha, double rho, double nu, double forward, double strike, double expiry_years) {
    const double zeta = nu / alpha * (forward - strike);
    const double x =
        std::log((std::sqrt(1.0 - 2.0 * rho * zeta + zeta * zeta) + zeta - rho) / (1.0 - rho));
    return alpha * zeta / x * (1.0 + (2.0 - 3.0 * rho * rho) * nu * nu * expiry_years / 24.0);
}

}

TEST_CASE("a normal sabr smile states the measured level at the money", "[normal_sabr]") {
    for (const double t : {0.25, 1.0, 10.0})
        CHECK(normal_sabr_vol(0.009, t, {.rho = -0.3, .nu = 0.5}, 0.0) == Catch::Approx(0.009));
}

TEST_CASE("a normal sabr smile off the money is hagan's beta zero formula", "[normal_sabr]") {
    const double atm = 0.0095;
    const double t = 2.0;
    const normal_sabr_shape shape{.rho = -0.25, .nu = 0.45};
    const double pin = 1.0 + (2.0 - 3.0 * shape.rho * shape.rho) * shape.nu * shape.nu * t / 24.0;
    const double alpha = atm / pin;
    for (const double d : {-2.0, -0.5, 1.5}) {
        const double strike = 0.03 + d * atm * std::sqrt(t);
        CHECK(normal_sabr_vol(atm, t, shape, d) ==
              Catch::Approx(hagan_normal_vol(alpha, shape.rho, shape.nu, 0.03, strike, t)));
    }
}

TEST_CASE("a negative rho lifts the strikes below the money, and no nu leaves the smile flat",
          "[normal_sabr]") {
    const normal_sabr_shape skewed{.rho = -0.4, .nu = 0.4};
    CHECK(normal_sabr_vol(0.01, 1.0, skewed, -1.0) > normal_sabr_vol(0.01, 1.0, skewed, 1.0));
    for (const double d : sabr_ladder)
        CHECK(normal_sabr_vol(0.01, 1.0, {.rho = -0.4, .nu = 0.0}, d) == Catch::Approx(0.01));
}

TEST_CASE("a smile with no negative density is placed on every level of its ladder",
          "[normal_sabr]") {
    const auto placed = place_normal_sabr(0.009, 5.0, {.rho = -0.2, .nu = 0.4}, sabr_ladder);
    REQUIRE(placed);
    REQUIRE(placed->size() == sabr_ladder.size());
    CHECK((*placed)[2] == Catch::Approx(0.009));
    CHECK((*placed)[0] > (*placed)[4]);
}

TEST_CASE("a smile whose wing has a negative density is refused as a butterfly", "[normal_sabr]") {
    const auto placed = place_normal_sabr(0.009, 30.0, {.rho = 0.95, .nu = 3.0}, sabr_ladder);
    REQUIRE_FALSE(placed);
    CHECK(placed.error().find("butterfly") != std::string::npos);
}

TEST_CASE("a smile is refused for a level, an expiry or a shape outside its domain",
          "[normal_sabr]") {
    CHECK_FALSE(place_normal_sabr(0.0, 1.0, {.rho = 0.0, .nu = 0.3}, sabr_ladder));
    CHECK_FALSE(place_normal_sabr(0.01, 0.0, {.rho = 0.0, .nu = 0.3}, sabr_ladder));
    CHECK_FALSE(place_normal_sabr(0.01, 1.0, {.rho = 1.0, .nu = 0.3}, sabr_ladder));
    CHECK_FALSE(place_normal_sabr(0.01, 1.0, {.rho = 0.0, .nu = -0.1}, sabr_ladder));
}

TEST_CASE("a later expiry whose total variance falls is a calendar breach, and one that grows is "
          "not",
          "[normal_sabr]") {
    const normal_sabr_shape shape{.rho = -0.2, .nu = 0.4};
    CHECK(calendar_breach({.expiry_years = 1.0, .atm = 0.010},
                          {.expiry_years = 2.0, .atm = 0.009},
                          shape,
                          sabr_ladder)
              .empty());
    const auto breach = calendar_breach({.expiry_years = 1.0, .atm = 0.010},
                                        {.expiry_years = 2.0, .atm = 0.006},
                                        shape,
                                        sabr_ladder);
    CHECK(breach.find("calendar") != std::string::npos);
}

TEST_CASE("a co-terminal triple inside the triangle has no residual, and one outside states how "
          "far",
          "[normal_sabr]") {
    CHECK(co_terminal_residual(0.009, 0.010, 5.0, 0.008, 5.0) == 0.0);
    CHECK(co_terminal_residual(0.012, 0.010, 5.0, 0.008, 5.0) == Catch::Approx(0.003));
    CHECK(co_terminal_residual(0.0005, 0.010, 5.0, 0.008, 5.0) == Catch::Approx(0.0005));
}

TEST_CASE("a premium that lifts every level alike neither makes nor clears a calendar breach",
          "[normal_sabr]") {
    const normal_sabr_shape shape{.rho = -0.2, .nu = 0.4};
    for (const double later_atm : {0.009, 0.006})
        for (const double lift : {1.0, 1.1, 2.0})
            CHECK(calendar_breach({.expiry_years = 1.0, .atm = 0.010 * lift},
                                  {.expiry_years = 2.0, .atm = later_atm * lift},
                                  shape,
                                  sabr_ladder)
                      .empty() == (later_atm == 0.009));
}
