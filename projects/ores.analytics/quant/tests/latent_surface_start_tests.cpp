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
#include "ores.analytics.quant/math/return_moments.hpp"
#include "ores.analytics.quant/service/latent_surface_generator.hpp"
#include "ores.analytics.quant/service/latent_surface_start.hpp"
#include <catch2/catch_approx.hpp>
#include <catch2/catch_test_macros.hpp>
#include <cmath>
#include <vector>

using namespace ores::analytics::quant;
using service::forecast_variance;
using service::latent_surface_expiry;
using service::start_from_law;

namespace {

/// A stressed spot: a variance of 16% a year now, reverting to 9% over about four months.
const domain::volatility_state stressed{.variance = 0.0256,
                                        .long_run_variance = 0.0081,
                                        .reversion = 3.0,
                                        .skewness = -0.3,
                                        .excess_kurtosis = 4.0};

const std::vector<latent_surface_expiry> ladder{{.expiry_id = "1M", .years = 1.0 / 12.0},
                                                {.expiry_id = "3M", .years = 0.25},
                                                {.expiry_id = "1Y", .years = 1.0},
                                                {.expiry_id = "5Y", .years = 5.0}};

service::latent_surface_dynamics still_dynamics(std::size_t segments) {
    service::latent_surface_dynamics d;
    d.variance_reversion.assign(segments, 2.0);
    d.variance_volatility.assign(segments, 0.05);
    d.skew_reversion = 3.0;
    d.skew_volatility = 0.3;
    d.curvature_reversion = 3.0;
    d.curvature_volatility = 0.3;
    const auto n = static_cast<Eigen::Index>(segments + 3);
    d.correlation = Eigen::MatrixXd::Identity(n, n);
    return d;
}

}

TEST_CASE("a variance forecast runs from the state now to its long-run level",
          "[latent_surface_start]") {
    CHECK(forecast_variance(stressed, 1e-9) == Catch::Approx(stressed.variance));
    CHECK(forecast_variance(stressed, 1e4) ==
          Catch::Approx(stressed.long_run_variance).epsilon(1e-3));
    // L + (v0 - L)(1 - e^(-kT)) / (kT) at T = 1, kT = 3.
    const double one_year = 0.0081 + (0.0256 - 0.0081) * (1.0 - std::exp(-3.0)) / 3.0;
    CHECK(forecast_variance(stressed, 1.0) == Catch::Approx(one_year));

    auto still = stressed;
    still.reversion = 0.0;
    CHECK(forecast_variance(still, 5.0) == still.variance);
}

TEST_CASE("each expiry starts at the variance its underlying's state forecasts to it",
          "[latent_surface_start]") {
    const auto start = start_from_law(stressed, ladder);
    REQUIRE(start.has_value());
    REQUIRE(start->expiries.size() == ladder.size());
    for (std::size_t i = 0; i < ladder.size(); ++i) {
        const auto& e = start->expiries[i];
        CHECK(e.expiry_id == ladder[i].expiry_id);
        CHECK(e.atm_total_variance ==
              Catch::Approx(forecast_variance(stressed, e.years) * e.years));
    }
    // A stressed state's term structure falls: the short expiry's volatility is above the long.
    const auto vol = [&](std::size_t i) {
        return std::sqrt(start->expiries[i].atm_total_variance / start->expiries[i].years);
    };
    CHECK(vol(0) > vol(3));
}

TEST_CASE("the skew and curvature follow the shape of the underlying's returns",
          "[latent_surface_start]") {
    const auto start = start_from_law(stressed, ladder);
    REQUIRE(start.has_value());
    CHECK(start->rho < 0.0);
    CHECK(start->eta > 0.01);

    auto right = stressed;
    right.skewness = 0.3;
    const auto mirrored = start_from_law(right, ladder);
    REQUIRE(mirrored.has_value());
    CHECK(mirrored->rho == Catch::Approx(-start->rho));
    CHECK(mirrored->eta == Catch::Approx(start->eta));

    auto fatter = stressed;
    fatter.excess_kurtosis = 8.0;
    const auto curved = start_from_law(fatter, ladder);
    REQUIRE(curved.has_value());
    CHECK(curved->eta > start->eta);

    // At one expiry the slope rho eta matches a third of the expiry's skewness.
    const std::vector<latent_surface_expiry> one{{.expiry_id = "1Y", .years = 1.0}};
    const auto single = start_from_law(stressed, one);
    REQUIRE(single.has_value());
    const auto shape = math::hold_in_gram_charlier_region(
        math::over_days({.skewness = -0.3, .excess_kurtosis = 4.0}, 252.0, 0.85));
    CHECK(single->rho * single->eta == Catch::Approx(shape.skewness / 3.0));
}

TEST_CASE("a normal underlying starts with no skew and the least curvature",
          "[latent_surface_start]") {
    auto normal = stressed;
    normal.skewness = 0.0;
    normal.excess_kurtosis = 0.0;
    const auto start = start_from_law(normal, ladder);
    REQUIRE(start.has_value());
    CHECK(start->rho == 0.0);
    CHECK(start->eta == Catch::Approx(0.01));
}

TEST_CASE("the generator starts at the law's surface", "[latent_surface_start]") {
    const auto start = start_from_law(stressed, ladder);
    REQUIRE(start.has_value());
    const auto generator =
        service::latent_surface_generator::make(*start, still_dynamics(ladder.size()), 1.0 / 252.0);
    REQUIRE(generator.has_value());
    CHECK(generator->surface().rho == Catch::Approx(start->rho));
}

TEST_CASE("the most skewed and fattest-tailed law starts without butterfly arbitrage",
          "[latent_surface_start]") {
    const domain::volatility_state wild{.variance = 1.0,
                                        .long_run_variance = 1.0,
                                        .reversion = 0.0,
                                        .skewness = -3.0,
                                        .excess_kurtosis = 40.0};
    const std::vector<latent_surface_expiry> short_ladder{{.expiry_id = "1D", .years = 1.0 / 252.0},
                                                          {.expiry_id = "1W", .years = 5.0 / 252.0},
                                                          {.expiry_id = "30Y", .years = 30.0}};
    const auto start = start_from_law(wild, short_ladder);
    REQUIRE(start.has_value());
    const double wing = 1.0 + std::abs(start->rho);
    CHECK(start->eta * start->eta * wing <= 4.0);
    for (const auto& e : start->expiries) {
        const double phi = start->eta / std::sqrt(e.atm_total_variance);
        CHECK(e.atm_total_variance * phi * wing < 4.0);
    }
}

TEST_CASE("a state or a ladder that cannot start a surface is refused", "[latent_surface_start]") {
    auto empty = stressed;
    empty.variance = 0.0;
    CHECK_FALSE(start_from_law(empty, ladder).has_value());

    auto backwards = stressed;
    backwards.reversion = -1.0;
    CHECK_FALSE(start_from_law(backwards, ladder).has_value());

    CHECK_FALSE(start_from_law(stressed, std::vector<latent_surface_expiry>{}).has_value());

    const std::vector<latent_surface_expiry> unordered{{.expiry_id = "1Y", .years = 1.0},
                                                       {.expiry_id = "3M", .years = 0.25}};
    CHECK_FALSE(start_from_law(stressed, unordered).has_value());
}
