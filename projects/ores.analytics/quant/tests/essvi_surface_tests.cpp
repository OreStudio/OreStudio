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
#include "ores.analytics.quant/service/essvi_surface.hpp"
#include <catch2/catch_approx.hpp>
#include <catch2/catch_test_macros.hpp>
#include <cmath>
#include <optional>
#include <random>

using namespace ores::analytics::quant::service;

namespace {

/// Whether the later slice's total variance is below the earlier's anywhere on [-3, 3].
bool crosses(const essvi_slice& earlier, const essvi_slice& later) {
    for (int i = -300; i <= 300; ++i) {
        const double k = i / 100.0;
        if (essvi_total_variance(later, k) < essvi_total_variance(earlier, k) - 1e-12)
            return true;
    }
    return false;
}

/// Whether the slice's density, Gatheral's g(k), is negative anywhere on [-3, 3].
bool negative_density(const essvi_slice& s) {
    const double h = 1e-4;
    for (int i = -300; i <= 300; ++i) {
        const double k = i / 100.0;
        const double w = essvi_total_variance(s, k);
        const double up = essvi_total_variance(s, k + h);
        const double down = essvi_total_variance(s, k - h);
        const double d1 = (up - down) / (2.0 * h);
        const double d2 = (up - 2.0 * w + down) / (h * h);
        const double g = (1.0 - k * d1 / (2.0 * w)) * (1.0 - k * d1 / (2.0 * w)) -
                         d1 * d1 / 4.0 * (1.0 / w + 0.25) + d2 / 2.0;
        if (g < -1e-6)
            return true;
    }
    return false;
}

}

TEST_CASE("a slice's total variance at the money is its theta", "[essvi_surface]") {
    const essvi_slice s{.theta = 0.02, .rho = -0.3, .psi = 0.1};
    CHECK(essvi_total_variance(s, 0.0) == Catch::Approx(0.02));
    CHECK(essvi_total_variance(s, -0.5) > essvi_total_variance(s, 0.5));
}

TEST_CASE("a slice free of arbitrage is held as it is", "[essvi_surface]") {
    const essvi_slice earlier{.theta = 0.01, .rho = -0.2, .psi = 0.05};
    const essvi_slice later{.theta = 0.02, .rho = -0.2, .psi = 0.08};
    REQUIRE(essvi_butterfly_free(later));
    REQUIRE(essvi_calendar_free(earlier, later));
    const auto held = hold_essvi_slice(later, earlier);
    CHECK(held.theta == later.theta);
    CHECK(held.rho == Catch::Approx(later.rho));
    CHECK(held.psi == Catch::Approx(later.psi));
}

TEST_CASE("every held slice has a positive density and never crosses the slice before it",
          "[essvi_surface]") {
    std::mt19937_64 rng(11);
    std::uniform_real_distribution<double> unit(0.0, 1.0);
    for (int n = 0; n < 4000; ++n) {
        const double theta1 = 0.001 + 0.5 * unit(rng);
        const auto earlier = hold_essvi_slice(
            {.theta = theta1, .rho = 2.0 * unit(rng) - 1.0, .psi = 3.0 * unit(rng)}, std::nullopt);
        const essvi_slice wanted{.theta = theta1 * (1.0 + 3.0 * unit(rng)) + 1e-6,
                                 .rho = 2.0 * unit(rng) - 1.0,
                                 .psi = 3.0 * unit(rng)};
        const auto held = hold_essvi_slice(wanted, earlier);
        INFO("pair " << n);
        CHECK(held.theta == wanted.theta);
        REQUIRE(essvi_butterfly_free(held));
        REQUIRE(essvi_calendar_free(earlier, held));
        REQUIRE_FALSE(negative_density(held));
        REQUIRE_FALSE(crosses(earlier, held));
    }
}

TEST_CASE("a slice whose theta does not rise is held alone and reported", "[essvi_surface]") {
    const essvi_slice earlier{.theta = 0.02, .rho = -0.2, .psi = 0.08};
    for (const double theta : {0.02, 0.01, std::nan("")}) {
        const auto held = hold_essvi_slice({.theta = theta, .rho = 0.5, .psi = 0.1}, earlier);
        const auto alone = hold_essvi_slice({.theta = theta, .rho = 0.5, .psi = 0.1}, std::nullopt);
        CHECK(held.rho == alone.rho);
        CHECK_FALSE(essvi_calendar_free(earlier, held));
    }
}

TEST_CASE("a surface's violations name each slice and its kind", "[essvi_surface]") {
    essvi_surface s;
    s.expiries = {{.expiry_id = "1M", .years = 1.0 / 12.0, .slice = {0.004, -0.2, 0.02}},
                  {.expiry_id = "3M", .years = 0.25, .slice = {0.012, 0.6, 0.021}},
                  {.expiry_id = "1Y", .years = 1.0, .slice = {0.04, 0.0, 3.9}}};
    const auto found = essvi_violations(s);
    REQUIRE(found.size() == 3);
    CHECK(found[0].expiry_id == "3M");
    CHECK(found[0].kind == essvi_arbitrage_kind::calendar);
    CHECK(found[1].expiry_id == "1Y");
    CHECK(found[1].kind == essvi_arbitrage_kind::butterfly);
    CHECK(found[2].expiry_id == "1Y");
    CHECK(found[2].kind == essvi_arbitrage_kind::calendar);

    hold_essvi_surface(s.expiries);
    CHECK(essvi_violations(s).empty());
}

TEST_CASE("expiries on underlyings of their own are held and checked each alone",
          "[essvi_surface]") {
    essvi_surface s;
    s.ladder = expiry_ladder::own_underlyings;
    s.expiries = {{.expiry_id = "1Y", .years = 1.0, .slice = {0.04, -0.2, 0.08}},
                  {.expiry_id = "5Y", .years = 5.0, .slice = {0.03, 0.6, 0.05}},
                  {.expiry_id = "10Y", .years = 10.0, .slice = {0.05, 0.0, 3.9}}};
    const auto found = essvi_violations(s);
    REQUIRE(found.size() == 1);
    CHECK(found[0].expiry_id == "10Y");
    CHECK(found[0].kind == essvi_arbitrage_kind::butterfly);

    const auto five = s.expiries[1].slice;
    hold_essvi_surface(s.expiries, s.ladder);
    CHECK(essvi_violations(s).empty());
    // The five-year slice, free of butterfly arbitrage alone, is not moved toward the one before.
    CHECK(s.expiries[1].slice.theta == five.theta);
    CHECK(s.expiries[1].slice.rho == five.rho);
    CHECK(s.expiries[1].slice.psi == five.psi);
}
