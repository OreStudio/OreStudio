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
#include "cost_measurement.hpp"
#include "ores.analytics.quant/math/return_moments.hpp"
#include "ores.analytics.quant/service/latent_surface_generator.hpp"
#include "ores.analytics.quant/service/latent_surface_start.hpp"
#include "ores.analytics.quant/service/process_factory.hpp"
#include "ores.analytics.quant/service/processes/black_karasinski_process.hpp"
#include "ores.analytics.quant/service/processes/cox_ingersoll_ross_process.hpp"
#include "ores.analytics.quant/service/processes/unspanned_variance_process.hpp"
#include "ores.analytics.quant/service/ssvi_calibration_engine.hpp"
#include "price_stream.hpp"
#include <algorithm>
#include <catch2/catch_approx.hpp>
#include <catch2/catch_test_macros.hpp>
#include <chrono>
#include <cmath>
#include <format>
#include <iostream>
#include <limits>
#include <memory>
#include <set>
#include <span>
#include <string_view>
#include <utility>
#include <vector>

using namespace ores::analytics::quant;
using service::forecast_variance;
using service::latent_surface_expiry;
using service::match_essvi_slice;
using service::smile_from_law;
using service::start_from_law;

namespace {

/// A stressed spot: a variance of 16% a year now, reverting to 9% over about four months.
const domain::volatility_state stressed{
    .factors = {{{.variance = 0.0256, .long_run_variance = 0.0081, .reversion = 3.0}}},
    .factor_count = 1,
    .skewness = -0.3,
    .excess_kurtosis = 4.0};

const std::vector<latent_surface_expiry> ladder{{.expiry_id = "1M", .years = 1.0 / 12.0},
                                                {.expiry_id = "3M", .years = 0.25},
                                                {.expiry_id = "1Y", .years = 1.0},
                                                {.expiry_id = "5Y", .years = 5.0}};

/// One lognormal factor at its long-run variance, so the forward curve is flat.
domain::volatility_state flat_factor(double xi, double k, double w, double rho) {
    return {.factors = {{{.variance = xi,
                          .long_run_variance = xi,
                          .reversion = k,
                          .volatility_of_variance = w,
                          .correlation = rho}}},
            .factor_count = 1};
}

/// The expansion's skew and curvature in closed form for one lognormal factor on a flat
/// curve, with x = kT (Bergomi and Guyon 2012).
std::pair<double, double> closed_form(double xi, double k, double w, double rho, double T) {
    const double x = k * T;
    const double e = std::exp(-x);
    const double c_x_xi = rho * w * std::pow(xi, 1.5) * T * T * (x - 1.0 + e) / (x * x);
    const double c_xi_xi =
        w * w * xi * xi * T * T * T * (2.0 * x - 3.0 + 4.0 * e - e * e) / (2.0 * x * x * x);
    const double c_mu = 1.5 * rho * rho * w * w * xi * xi * T * T * T *
                        (x * (1.0 + e) - 2.0 * (1.0 - e)) / (x * x * x);
    const double v = xi * T;
    const double sigma = std::sqrt(xi);
    return {
        sigma *
            (c_x_xi / (2.0 * v * v) + (4.0 * c_mu * v - 3.0 * c_x_xi * c_x_xi) / (8.0 * v * v * v)),
        sigma * (4.0 * c_mu * v + c_xi_xi * v - 6.0 * c_x_xi * c_x_xi) / (8.0 * std::pow(v, 4))};
}

/// The implied volatility of an eSSVI slice at the log-moneyness k.
double slice_volatility(const service::essvi_slice& s, double years, double k) {
    const double phi = s.psi / s.theta;
    const double w = 0.5 * s.theta *
                     (1.0 + s.rho * phi * k +
                      std::sqrt((phi * k + s.rho) * (phi * k + s.rho) + 1.0 - s.rho * s.rho));
    return std::sqrt(w / years);
}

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
    CHECK(forecast_variance(stressed, 1e-9) == Catch::Approx(stressed.variance()));
    CHECK(forecast_variance(stressed, 1e4) ==
          Catch::Approx(stressed.long_run_variance()).epsilon(1e-3));
    // L + (v0 - L)(1 - e^(-kT)) / (kT) at T = 1, kT = 3.
    const double one_year = 0.0081 + (0.0256 - 0.0081) * (1.0 - std::exp(-3.0)) / 3.0;
    CHECK(forecast_variance(stressed, 1.0) == Catch::Approx(one_year));

    // Two factors forecast the sum of their forecasts: a slow one reverting at one a year from
    // 0.004 to 0.002 adds its own term.
    auto two = stressed;
    two.factors[1] = {.variance = 0.004, .long_run_variance = 0.002, .reversion = 1.0};
    two.factor_count = 2;
    const double slow = 0.002 + 0.002 * (1.0 - std::exp(-1.0));
    CHECK(forecast_variance(two, 1.0) == Catch::Approx(one_year + slow));

    // A short-run deviation below its mean of zero lowers the forecast and fades with the
    // expiry.
    auto under = stressed;
    under.factors[1] = {.variance = -0.004, .reversion = 20.0};
    under.factor_count = 2;
    CHECK(forecast_variance(under, 1e-9) == Catch::Approx(stressed.variance() - 0.004));
    CHECK(forecast_variance(under, 1.0) ==
          Catch::Approx(one_year - 0.004 * (1.0 - std::exp(-20.0)) / 20.0));
    CHECK(start_from_law(under, ladder).has_value());

    // Positive now, but a fast factor falls to its low level while a slow deviation below zero
    // lingers: the one-year forecast is below zero, and no surface starts from it.
    domain::volatility_state crossing{
        .factors = {{{.variance = 2.0, .long_run_variance = 0.1, .reversion = 100.0},
                     {.variance = -1.5, .reversion = 1.0}}},
        .factor_count = 2};
    REQUIRE(crossing.variance() > 0.0);
    CHECK(forecast_variance(crossing, 1.0) < 0.0);
    const auto refused = start_from_law(crossing, ladder);
    REQUIRE_FALSE(refused);
    CHECK(refused.error().starts_with("The volatility state forecasts no positive variance to"));

    auto still = stressed;
    still.factors[0].reversion = 0.0;
    CHECK(forecast_variance(still, 5.0) == still.variance());
}

TEST_CASE("each expiry starts at the variance its underlying's state forecasts to it",
          "[latent_surface_start]") {
    const auto start = start_from_law(stressed, ladder);
    REQUIRE(start.has_value());
    REQUIRE(start->expiries.size() == ladder.size());
    for (std::size_t i = 0; i < ladder.size(); ++i) {
        const auto& e = start->expiries[i];
        CHECK(e.expiry_id == ladder[i].expiry_id);
        CHECK(e.slice.theta == Catch::Approx(forecast_variance(stressed, e.years) * e.years));
    }
    // A stressed state's term structure falls: the short expiry's volatility is above the long.
    const auto vol = [&](std::size_t i) {
        return std::sqrt(start->expiries[i].slice.theta / start->expiries[i].years);
    };
    CHECK(vol(0) > vol(3));
}

TEST_CASE("the skew and curvature follow the shape of the underlying's returns",
          "[latent_surface_start]") {
    const auto start = start_from_law(stressed, ladder);
    REQUIRE(start.has_value());
    auto right = stressed;
    right.skewness = 0.3;
    const auto mirrored = start_from_law(right, ladder);
    REQUIRE(mirrored.has_value());
    auto fatter = stressed;
    fatter.excess_kurtosis = 8.0;
    const auto curved = start_from_law(fatter, ladder);
    REQUIRE(curved.has_value());
    for (std::size_t i = 0; i < ladder.size(); ++i) {
        const auto& slice = start->expiries[i].slice;
        CHECK(slice.rho < 0.0);
        CHECK(slice.psi > 0.01 * std::sqrt(slice.theta));
        CHECK(mirrored->expiries[i].slice.rho == Catch::Approx(-slice.rho));
        CHECK(mirrored->expiries[i].slice.psi == Catch::Approx(slice.psi));
        CHECK(curved->expiries[i].slice.psi > slice.psi);
    }

    // Each expiry has a slice of its own: the Gram-Charlier skew falls with the root of the
    // expiry, so the short slice is more skewed than the long one.
    const auto slope = [&](std::size_t i) {
        const auto& s = start->expiries[i].slice;
        return s.rho * s.psi / std::sqrt(s.theta);
    };
    CHECK(std::abs(slope(0)) > std::abs(slope(ladder.size() - 1)));

    // At one expiry the slope rho psi / sqrt(theta) matches a third of the expiry's skewness.
    const std::vector<latent_surface_expiry> one{{.expiry_id = "1Y", .years = 1.0}};
    const auto single = start_from_law(stressed, one);
    REQUIRE(single.has_value());
    const auto shape = math::hold_in_gram_charlier_region(
        math::over_days({.skewness = -0.3, .excess_kurtosis = 4.0}, 252.0));
    const auto& s = single->expiries.front().slice;
    CHECK(s.rho * s.psi / std::sqrt(s.theta) == Catch::Approx(shape.skewness / 3.0));
}

TEST_CASE("a normal underlying starts with no skew and the least curvature",
          "[latent_surface_start]") {
    auto normal = stressed;
    normal.skewness = 0.0;
    normal.excess_kurtosis = 0.0;
    const auto start = start_from_law(normal, ladder);
    REQUIRE(start.has_value());
    for (const auto& e : start->expiries) {
        CHECK(e.slice.rho == 0.0);
        CHECK(e.slice.psi == Catch::Approx(service::essvi_psi_floor * std::sqrt(e.slice.theta)));
    }
}

TEST_CASE("the generator starts at the law's surface", "[latent_surface_start]") {
    const auto start = start_from_law(stressed, ladder);
    REQUIRE(start.has_value());
    const auto generator =
        service::latent_surface_generator::make(*start, still_dynamics(ladder.size()), 1.0 / 252.0);
    REQUIRE(generator.has_value());
    for (std::size_t i = 0; i < ladder.size(); ++i) {
        CHECK(generator->surface().expiries[i].slice.rho ==
              Catch::Approx(start->expiries[i].slice.rho));
        CHECK(generator->surface().expiries[i].slice.psi ==
              Catch::Approx(start->expiries[i].slice.psi));
    }
}

TEST_CASE("the most skewed and fattest-tailed law starts without static arbitrage",
          "[latent_surface_start]") {
    const domain::volatility_state wild{.factors = {{{.variance = 1.0, .long_run_variance = 1.0}}},
                                        .factor_count = 1,
                                        .skewness = -3.0,
                                        .excess_kurtosis = 40.0};
    const std::vector<latent_surface_expiry> short_ladder{{.expiry_id = "1D", .years = 1.0 / 252.0},
                                                          {.expiry_id = "1W", .years = 5.0 / 252.0},
                                                          {.expiry_id = "30Y", .years = 30.0}};
    const auto start = start_from_law(wild, short_ladder);
    REQUIRE(start.has_value());
    CHECK(service::essvi_violations(*start).empty());
}

TEST_CASE("a swaption pillar starts at its short rate's volatility carried by the projection",
          "[latent_surface_start]") {
    constexpr double sigma = 0.01;
    constexpr double a = 0.05;
    const domain::volatility_state hull_white{
        .factors = {{{.variance = sigma * sigma, .long_run_variance = sigma * sigma}}},
        .factor_count = 1,
        .backbone = 0.0,
        .level_reversion = a};
    for (const auto [expiry, term] :
         {std::pair{1.0, 10.0}, std::pair{5.0, 5.0}, std::pair{0.25, 2.0}}) {
        const auto vol = service::swaption_atm_normal_volatility(
            hull_white, {.expiry_years = expiry, .term_years = term});
        REQUIRE(vol);
        const double expected =
            sigma * std::sqrt((1.0 - std::exp(-2.0 * a * expiry)) / (2.0 * a * expiry)) *
            (1.0 - std::exp(-a * term)) / (a * term);
        CHECK(*vol == Catch::Approx(expected));
    }

    // A short rate stressed above its long-run variance quotes higher at a short expiry than a
    // long one, as its forecast falls back.
    auto stressed = hull_white;
    stressed.factors[0].variance = 4e-4;
    stressed.factors[0].reversion = 2.0;
    const auto short_expiry = service::swaption_atm_normal_volatility(
        stressed, {.expiry_years = 0.25, .term_years = 5.0});
    const auto long_expiry = service::swaption_atm_normal_volatility(
        stressed, {.expiry_years = 10.0, .term_years = 5.0});
    REQUIRE(short_expiry);
    REQUIRE(long_expiry);
    CHECK(*short_expiry > 1.5 * *long_expiry);
}

TEST_CASE("a swap tenor whose variance does not move starts a flat smile the generator accepts",
          "[latent_surface_start]") {
    const domain::volatility_state hull_white{
        .factors = {{{.variance = 1e-4, .long_run_variance = 1e-4}}},
        .factor_count = 1,
        .backbone = 0.0,
        .level_reversion = 0.05};
    const auto start = service::start_swaption_tenor(hull_white, ladder, 10.0);
    REQUIRE(start);
    REQUIRE(start->expiries.size() == ladder.size());
    for (std::size_t i = 0; i < ladder.size(); ++i) {
        const auto vol = service::swaption_atm_normal_volatility(
            hull_white, {.expiry_years = ladder[i].years, .term_years = 10.0});
        REQUIRE(vol);
        const auto& slice = start->expiries[i].slice;
        CHECK(slice.theta == Catch::Approx(*vol * *vol * ladder[i].years));
        CHECK(slice.rho == 0.0);
        CHECK(slice.psi == Catch::Approx(service::essvi_psi_floor * std::sqrt(slice.theta)));
    }
    const auto generator =
        service::latent_surface_generator::make(*start, still_dynamics(ladder.size()), 1.0 / 252.0);
    CHECK(generator.has_value());

    const auto refusal = [&](const domain::volatility_state& state,
                             std::span<const service::latent_surface_expiry> expiries,
                             double term) {
        const auto refused = service::start_swaption_tenor(state, expiries, term);
        REQUIRE_FALSE(refused);
        return refused.error();
    };
    CHECK(refusal({}, ladder, 10.0) == "A volatility state carries one to 2 variance factors.");
    auto empty = hull_white;
    empty.factors[0].variance = 0.0;
    CHECK(refusal(empty, ladder, 10.0) ==
          "The volatility state's variances must be positive and finite.");
    auto perfect = hull_white;
    perfect.factors[0].correlation = 1.5;
    CHECK(refusal(perfect, ladder, 10.0) == "A variance factor's correlation must lie in [-1, 1].");
    auto jittery = hull_white;
    jittery.factors[0].volatility_of_variance = -0.1;
    CHECK(refusal(jittery, ladder, 10.0) ==
          "A variance factor's volatility of variance must be finite and not negative.");
    auto crowded = hull_white;
    crowded.factor_count = 3;
    CHECK(refusal(crowded, ladder, 10.0) ==
          "A volatility state carries one to 2 variance factors.");
    auto stuck = hull_white;
    stuck.factors[1] = {.variance = -0.5e-4};
    stuck.factor_count = 2;
    CHECK(refusal(stuck, ladder, 10.0) == "A variance factor below zero must revert.");
    auto tangled = hull_white;
    tangled.factor_correlation = -2.0;
    CHECK(refusal(tangled, ladder, 10.0) ==
          "The volatility state's factor correlation must lie in [-1, 1].");
    auto steep = hull_white;
    steep.backbone = 2.0;
    CHECK(refusal(steep, ladder, 10.0) == "The volatility state's backbone must lie in [0, 1].");
    auto receding = hull_white;
    receding.level_reversion = -0.1;
    CHECK(refusal(receding, ladder, 10.0) ==
          "The volatility state's level reversion must be finite and not negative.");
    auto unbounded = hull_white;
    unbounded.level_reversion = std::numeric_limits<double>::infinity();
    CHECK(refusal(unbounded, ladder, 10.0) ==
          "The volatility state's level reversion must be finite and not negative.");
    CHECK(refusal(hull_white, {}, 10.0) == "A surface needs at least one expiry.");
    const std::vector<service::latent_surface_expiry> endless{
        {.expiry_id = "1Y", .years = 1.0},
        {.expiry_id = "never", .years = std::numeric_limits<double>::infinity()}};
    CHECK(refusal(hull_white, endless, 10.0) == "The expiry 'never' is not a finite length.");
    CHECK_FALSE(service::start_swaption_tenor(hull_white, ladder, 0.0));

    // A short rate stressed far above a tiny long-run variance, reverting fast, with a strong
    // level reversion: the five-year pillar's normal total variance is below the one-year's.
    auto falling = hull_white;
    falling.factors[0].variance = 4e-4;
    falling.factors[0].long_run_variance = 1e-6;
    falling.factors[0].reversion = 2.0;
    falling.level_reversion = 0.5;
    const std::vector<service::latent_surface_expiry> one_and_five{
        {.expiry_id = "1Y", .years = 1.0}, {.expiry_id = "5Y", .years = 5.0}};
    const auto fell = service::start_swaption_tenor(falling, one_and_five, 10.0);
    REQUIRE(fell);
    CHECK(fell->ladder == service::expiry_ladder::own_underlyings);
    CHECK(fell->expiries[1].slice.theta < fell->expiries[0].slice.theta);
    CHECK(service::essvi_violations(*fell).empty());
    const auto follows =
        service::latent_surface_generator::make(*fell, still_dynamics(2), 1.0 / 252.0);
    REQUIRE(follows);
    CHECK(follows->surface().expiries[1].slice.theta ==
          Catch::Approx(fell->expiries[1].slice.theta));

    // The same ladder on one underlying would cross itself, and the generator refuses it.
    auto crossing = *fell;
    crossing.ladder = service::expiry_ladder::one_underlying;
    CHECK_FALSE(service::latent_surface_generator::make(crossing, still_dynamics(2), 1.0 / 252.0));
}

TEST_CASE("a swaption tenor's smile is the normal SABR smile of its short rate's law",
          "[latent_surface_start]") {
    // A variance that barely reverts, so the law is SABR's with beta zero: alpha the rate's
    // volatility, nu half the volatility of its variance. Hagan et al. (2002) give the Bachelier
    // smile alpha + rho nu m / 2 + (2 - 3 rho^2) nu^2 m^2 / (12 alpha) in the strike's distance m.
    constexpr double alpha = 0.01;
    constexpr double w = 0.6;
    constexpr double rho = -0.4;
    const domain::volatility_state sabr{.factors = {{{.variance = alpha * alpha,
                                                      .long_run_variance = alpha * alpha,
                                                      .reversion = 1e-6,
                                                      .volatility_of_variance = w,
                                                      .correlation = rho}}},
                                        .factor_count = 1,
                                        .backbone = 0.0,
                                        .level_reversion = 0.0};
    const double nu = w / 2.0;
    const std::vector<latent_surface_expiry> expiries{{.expiry_id = "3M", .years = 0.25},
                                                      {.expiry_id = "1Y", .years = 1.0},
                                                      {.expiry_id = "5Y", .years = 5.0}};
    auto law = service::swaption_tenor_law(expiries, 1.0, 0.0);
    REQUIRE(law);
    REQUIRE(law->read(sabr));
    for (const auto& r : law->readings()) {
        CHECK(std::sqrt(r.smile.atm_variance) == Catch::Approx(alpha).epsilon(1e-6));
        CHECK(r.smile.skew == Catch::Approx(rho * nu / 2.0).epsilon(1e-5));
        CHECK(r.smile.curvature ==
              Catch::Approx((2.0 - 3.0 * rho * rho) * nu * nu / (12.0 * alpha)).epsilon(1e-5));
    }

    // A longer swap with a reverting level moves by its projection factor: its volatility by
    // the factor, its skew not at all, and its curvature by its inverse.
    auto reverting = sabr;
    reverting.level_reversion = 0.05;
    auto projected = service::swaption_tenor_law(expiries, 10.0, 0.05);
    REQUIRE(projected);
    REQUIRE(projected->read(reverting));
    for (std::size_t j = 0; j < expiries.size(); ++j) {
        const auto vol = service::swaption_atm_normal_volatility(
            reverting, {.expiry_years = expiries[j].years, .term_years = 10.0});
        REQUIRE(vol);
        const double f = *vol / alpha;
        const auto& r = projected->readings()[j];
        CHECK(std::sqrt(r.smile.atm_variance) == Catch::Approx(*vol).epsilon(1e-6));
        CHECK(r.smile.skew == Catch::Approx(law->readings()[j].smile.skew).epsilon(1e-9));
        CHECK(r.smile.curvature ==
              Catch::Approx(law->readings()[j].smile.curvature / f).epsilon(1e-9));
    }
}

TEST_CASE("a rate's backbone adds the smile its level gives, read at its forward",
          "[latent_surface_start]") {
    // A square-root rate with a still variance: its smile is the backbone's alone. Hagan et al.
    // (2002) give it as sigma F^-beta (1 - beta)(F - K) / (F^(1 - beta) - K^(1 - beta)), whose
    // slope and half its second derivative at the money are taken here by differences.
    constexpr double sigma = 0.008;
    constexpr double beta = 0.5;
    const domain::volatility_state cir{
        .factors = {{{.variance = sigma * sigma, .long_run_variance = sigma * sigma}}},
        .factor_count = 1,
        .backbone = beta,
        .level_reversion = 0.0};
    const std::vector<latent_surface_expiry> expiries{{.expiry_id = "1Y", .years = 1.0},
                                                      {.expiry_id = "5Y", .years = 5.0}};
    const std::vector<double> forwards{0.03, 0.045};
    auto law = service::swaption_tenor_law(expiries, 1.0, 0.0);
    REQUIRE(law);
    REQUIRE(law->read(cir, {}, forwards));
    const auto hagan = [&](double f, double k) {
        return sigma * std::pow(f, -beta) * (1.0 - beta) * (f - k) /
               (std::pow(f, 1.0 - beta) - std::pow(k, 1.0 - beta));
    };
    for (std::size_t j = 0; j < expiries.size(); ++j) {
        const double f = forwards[j];
        const double h = 1e-4;
        const double up = hagan(f, f + h);
        const double down = hagan(f, f - h);
        const auto& r = law->readings()[j];
        CHECK(r.smile.skew == Catch::Approx((up - down) / (2.0 * h)).epsilon(1e-5));
        CHECK(r.smile.curvature ==
              Catch::Approx((up + down - 2.0 * sigma) / (2.0 * h * h)).epsilon(1e-3));
        CHECK(r.backbone_skew == r.smile.skew);
        CHECK(r.expansion_skew == 0.0);
        // Below a backbone of two the smile curves down. Its skew is steep enough for a slice
        // to show that, so only rho's bound holds the slice, and no floor on the curvature.
        CHECK(r.smile.curvature < 0.0);
        CHECK(r.held_by == static_cast<std::uint8_t>(service::law_bound::rho_bound));
    }
    CHECK(service::essvi_violations(
              service::essvi_surface{.expiries = {law->expiries().begin(), law->expiries().end()},
                                     .ladder = service::expiry_ladder::own_underlyings})
              .empty());

    // The backbone reads a forward for every expiry, and a positive one.
    const auto refused = [&](std::vector<double> given) {
        const auto read = law->read(cir, {}, given);
        REQUIRE_FALSE(read);
        return read.error();
    };
    CHECK(refused({}) == "A rate whose backbone is 0.5 reads its smile at each expiry's forward, "
                         "and 0 forward(s) are given for 2 expiries.");
    CHECK(refused({0.03, -0.01}) ==
          "A rate whose backbone is 0.5 reads its smile at a positive, finite forward.");

    // A normal rate reads no forward.
    auto normal = cir;
    normal.backbone = 0.0;
    REQUIRE(law->read(normal));
    CHECK(law->readings().front().backbone_skew == 0.0);
}

TEST_CASE("a level-driven rate's smile skew is its backbone's alone, counted once",
          "[latent_surface_start]") {
    // A square-root and a lognormal rate's variance move only as the rate does. Read from the
    // processes' own states, the law gives the skew Hagan et al. (2002) give the backbone, and
    // no second skew from a factor that states the same motion.
    service::cox_ingersoll_ross_process cir(0.3, 0.04, 0.05, 0.038, price_stream(7));
    service::black_karasinski_process bk(0.2, std::log(0.04), 0.25, 0.038, price_stream(7));
    const std::vector<latent_surface_expiry> expiries{{.expiry_id = "2Y", .years = 2.0}};
    const std::vector<double> forwards{0.038};
    for (const auto& state :
         {cir.physical_volatility().value(), bk.physical_volatility().value()}) {
        auto law = service::swaption_tenor_law(expiries, 2.0, state.level_reversion);
        REQUIRE(law);
        REQUIRE(law->read(state, {}, forwards));
        const auto& r = law->readings().front();
        CHECK(r.expansion_skew == 0.0);
        CHECK(r.backbone_skew > 0.0);
        CHECK(r.smile.skew == Catch::Approx(r.backbone_skew));
    }
}

TEST_CASE("an unspanned variance gives a square-root rate's smile the leverage it states",
          "[latent_surface_start]") {
    // The backbone states the level's skew; what the smile keeps beyond it is the unspanned
    // factor's, so a negative correlation flattens a square-root rate's smile and none leaves it.
    const std::vector<latent_surface_expiry> expiries{{.expiry_id = "2Y", .years = 2.0}};
    const std::vector<double> forwards{0.038};
    const auto reading = [&](double correlation) {
        auto rate = std::make_unique<service::cox_ingersoll_ross_process>(
            0.3, 0.04, 0.05, 0.038, price_stream(7));
        rate->next();
        service::unspanned_variance_process p(
            std::move(rate),
            {.reversion = 1.0, .volatility_of_variance = 0.6, .correlation = correlation},
            price_stream(8),
            1.0 / 252.0);
        auto law = service::swaption_tenor_law(expiries, 2.0, 0.3);
        REQUIRE(law);
        REQUIRE(law->read(p.physical_volatility().value(), {}, forwards));
        return law->readings().front();
    };
    const auto none = reading(0.0);
    const auto negative = reading(-0.4);
    CHECK(none.expansion_skew == Catch::Approx(0.0).margin(1e-12));
    CHECK(negative.expansion_skew < 0.0);
    CHECK(negative.smile.skew < none.smile.skew);
    CHECK(negative.backbone_skew == Catch::Approx(none.backbone_skew));
}

TEST_CASE("a state or a ladder that cannot start a surface is refused", "[latent_surface_start]") {
    auto empty = stressed;
    empty.factors[0].variance = 0.0;
    CHECK_FALSE(start_from_law(empty, ladder).has_value());

    auto backwards = stressed;
    backwards.factors[0].reversion = -1.0;
    CHECK_FALSE(start_from_law(backwards, ladder).has_value());

    CHECK_FALSE(start_from_law(stressed, std::vector<latent_surface_expiry>{}).has_value());

    const std::vector<latent_surface_expiry> unordered{{.expiry_id = "1Y", .years = 1.0},
                                                       {.expiry_id = "3M", .years = 0.25}};
    CHECK_FALSE(start_from_law(stressed, unordered).has_value());
}

TEST_CASE("a surface over a stressed spot quotes the stress and settles as the spot calms",
          "[latent_surface_start]") {
    constexpr double ticks_per_day = 24.0;
    auto spot = service::process_factory::make_gjr_garch_process(
        "geometric",
        {0.0},
        {0.0006},
        {1.0},
        100.0,
        price_stream(31),
        {.alpha = 0.03, .gamma = 0.04, .beta = 0.90},
        ticks_per_day,
        4.0);
    const auto stressed_now = spot->physical_volatility();
    REQUIRE(stressed_now);
    auto calm = *stressed_now;
    calm.factors[0].variance = calm.factors[0].long_run_variance;

    const auto start = start_from_law(calm, ladder);
    REQUIRE(start);
    auto g =
        service::latent_surface_generator::make(*start, still_dynamics(ladder.size()), 1.0 / 252.0);
    REQUIRE(g);
    const double calm_atm =
        std::sqrt(g->surface().expiries.front().slice.theta / g->surface().expiries.front().years);

    auto factors = price_stream(32);
    std::vector<double> atm;
    std::vector<double> forecast;
    for (int day = 0; day < 120; ++day) {
        const auto state = spot->physical_volatility();
        REQUIRE(state);
        const auto law = start_from_law(*state, ladder);
        REQUIRE(law);
        std::vector<service::essvi_slice> slices;
        for (const auto& e : law->expiries)
            slices.push_back(e.slice);
        REQUIRE(g->follow(slices));
        const auto& s = g->step(0.0, factors);
        REQUIRE(service::essvi_violations(s).empty());
        const auto& front = s.expiries.front();
        atm.push_back(std::sqrt(front.slice.theta / front.years));
        forecast.push_back(std::sqrt(slices.front().theta / front.years));
        spot->next(ticks_per_day);
    }

    const auto mean = [](const std::vector<double>& v, std::size_t from, std::size_t to) {
        double sum = 0.0;
        for (std::size_t k = from; k < to; ++k)
            sum += v[k];
        return sum / static_cast<double>(to - from);
    };
    const double stressed_atm = mean(atm, 0, 10);
    const double settled_atm = mean(atm, atm.size() - 10, atm.size());
    CHECK(mean(forecast, 0, 10) > 1.5 * calm_atm);
    CHECK(stressed_atm > 1.4 * calm_atm);
    CHECK(settled_atm < 0.8 * stressed_atm);
    CHECK(settled_atm < 1.3 * calm_atm);
}

TEST_CASE("a surface starts from a component spot whose short run sits below its level",
          "[latent_surface_start]") {
    auto spot = service::process_factory::make_gjr_garch_process(
        "geometric",
        {0.0},
        {0.0006},
        {1.0},
        100.0,
        price_stream(41),
        {.alpha = 0.03, .gamma = 0.06, .beta = 0.85},
        24.0,
        0.6,
        math::long_run_component{.persistence = 0.995, .reaction = 0.02},
        1.5);
    const auto state = spot->physical_volatility();
    REQUIRE(state);
    REQUIRE(state->factor_count == 2);
    CHECK(state->factors[1].variance < 0.0);
    CHECK(state->variance() > 0.0);

    const auto start = start_from_law(*state, ladder);
    REQUIRE(start);
    // The average variance over a horizon starts at the day's variance, rises as the deviation
    // fades toward the raised level, and falls toward the long-run variance as the level fades.
    const double now = forecast_variance(*state, 1.0 / 252.0);
    const double quarter = forecast_variance(*state, 0.25);
    const double decade = forecast_variance(*state, 10.0);
    CHECK(now == Catch::Approx(state->variance()).epsilon(0.1));
    CHECK(quarter > now);
    CHECK(decade < quarter);
    CHECK(decade > state->factors[0].long_run_variance);
}

TEST_CASE("the law's smile is the Bergomi-Guyon expansion for one lognormal factor",
          "[latent_surface_start]") {
    struct law {
        double xi, k, w, rho, years;
    };
    for (const auto& l : {law{0.01, 1.0, 1.5, -0.5, 1.0},
                          law{0.01, 4.0, 1.0, -0.7, 0.5},
                          law{0.04, 0.5, 1.0, -0.6, 2.0},
                          law{0.0081, 12.9, 1.12, -0.3, 1.0 / 52.0},
                          law{0.01, 1.0, 1.5, 0.3, 5.0}}) {
        const auto smile = smile_from_law(flat_factor(l.xi, l.k, l.w, l.rho), l.years);
        REQUIRE(smile.has_value());
        const auto [skew, curvature] = closed_form(l.xi, l.k, l.w, l.rho, l.years);
        CHECK(smile->atm_variance == Catch::Approx(l.xi));
        CHECK(smile->skew == Catch::Approx(skew).epsilon(1e-4));
        CHECK(smile->curvature == Catch::Approx(curvature).epsilon(1e-4));
    }

    // With no correlation there is no skew, and the volatility of variance alone curves the
    // smile. A correlation of the other sign turns the skew over and keeps the curvature; the
    // skew's second-order term is even in the correlation, so the two differ by twice it.
    const auto uncorrelated = smile_from_law(flat_factor(0.01, 1.0, 1.5, 0.0), 1.0);
    REQUIRE(uncorrelated.has_value());
    CHECK(uncorrelated->skew == 0.0);
    CHECK(uncorrelated->curvature > 0.0);
    const auto down = smile_from_law(flat_factor(0.01, 1.0, 1.5, -0.5), 1.0);
    const auto up = smile_from_law(flat_factor(0.01, 1.0, 1.5, 0.5), 1.0);
    REQUIRE(down.has_value());
    REQUIRE(up.has_value());
    CHECK(down->skew < 0.0);
    CHECK(up->skew > 0.0);
    CHECK(up->skew + down->skew == Catch::Approx(closed_form(0.01, 1.0, 1.5, 0.5, 1.0).first +
                                                 closed_form(0.01, 1.0, 1.5, -0.5, 1.0).first));
    CHECK(std::abs(up->skew + down->skew) < 0.05 * up->skew);
    CHECK(up->curvature == Catch::Approx(down->curvature));

    // A factor that reverts fast curves the long expiries least.
    const auto slow = smile_from_law(flat_factor(0.01, 0.5, 1.0, 0.0), 1.0);
    const auto fast = smile_from_law(flat_factor(0.01, 12.9, 1.0, 0.0), 1.0);
    REQUIRE(slow.has_value());
    REQUIRE(fast.has_value());
    CHECK(fast->curvature < slow->curvature / 10.0);
}

TEST_CASE("two factors that move as one give the smile of one", "[latent_surface_start]") {
    const auto one = flat_factor(0.01, 2.0, 1.2, -0.4);
    domain::volatility_state two{.factors = {{{.variance = 0.004,
                                               .long_run_variance = 0.004,
                                               .reversion = 2.0,
                                               .volatility_of_variance = 0.5,
                                               .correlation = -0.4},
                                              {.variance = 0.006,
                                               .long_run_variance = 0.006,
                                               .reversion = 2.0,
                                               .volatility_of_variance = 0.7,
                                               .correlation = -0.4}}},
                                 .factor_count = 2,
                                 .factor_correlation = 1.0};
    const auto a = smile_from_law(one, 0.5);
    const auto b = smile_from_law(two, 0.5);
    REQUIRE(a.has_value());
    REQUIRE(b.has_value());
    CHECK(b->atm_variance == Catch::Approx(a->atm_variance));
    CHECK(b->skew == Catch::Approx(a->skew).epsilon(1e-9));
    CHECK(b->curvature == Catch::Approx(a->curvature).epsilon(1e-9));

    // Independent shocks curve the smile less than shocks that move together.
    two.factor_correlation = 0.0;
    const auto apart = smile_from_law(two, 0.5);
    REQUIRE(apart.has_value());
    CHECK(apart->curvature < a->curvature);
}

TEST_CASE("the independent part adds its Gram-Charlier smile", "[latent_surface_start]") {
    auto state = flat_factor(0.01, 1.0, 0.0, 0.0);
    state.skewness = -0.3;
    state.excess_kurtosis = 4.0;
    const auto smile = smile_from_law(state, 0.25);
    REQUIRE(smile.has_value());
    const auto shape = math::hold_in_gram_charlier_region(
        math::over_days({.skewness = -0.3, .excess_kurtosis = 4.0}, 0.25 * 252.0));
    CHECK(smile->skew == Catch::Approx(shape.skewness / (6.0 * std::sqrt(0.25))));
    CHECK(smile->curvature == Catch::Approx(shape.excess_kurtosis / (24.0 * 0.1 * 0.25)));
}

TEST_CASE("the law refuses what it cannot read", "[latent_surface_start]") {
    auto rate = flat_factor(0.01, 1.0, 1.0, 0.0);
    rate.backbone = 0.0;
    const auto refused = smile_from_law(rate, 1.0);
    REQUIRE_FALSE(refused);
    CHECK(refused.error().contains("backbone"));
    CHECK_FALSE(smile_from_law(flat_factor(0.01, 1.0, 1.0, 0.0), 0.0));
    CHECK_FALSE(
        smile_from_law(flat_factor(0.01, 1.0, 1.0, 0.0), std::numeric_limits<double>::infinity()));
}

TEST_CASE("an eSSVI slice takes the smile's level, skew and curvature at the money",
          "[latent_surface_start]") {
    const double years = 0.5;
    const service::law_smile smile{.atm_variance = 0.01, .skew = -0.15, .curvature = 0.3};
    const auto slice = match_essvi_slice(smile, years);
    CHECK(slice.theta == Catch::Approx(0.005));
    const double h = 1e-4;
    const double up = slice_volatility(slice, years, h);
    const double at = slice_volatility(slice, years, 0.0);
    const double down = slice_volatility(slice, years, -h);
    CHECK(at == Catch::Approx(0.1));
    CHECK((up - down) / (2.0 * h) == Catch::Approx(smile.skew).epsilon(1e-6));
    CHECK((up - 2.0 * at + down) / (2.0 * h * h) == Catch::Approx(smile.curvature).epsilon(1e-4));
    const double wing = 1.0 + std::abs(slice.rho);
    CHECK(slice.psi * wing < 4.0);
    CHECK(slice.psi * slice.psi * wing <= 4.0 * slice.theta);
}

TEST_CASE("an eSSVI slice gives up curvature rather than admit butterfly arbitrage",
          "[latent_surface_start]") {
    const double years = 2.0;
    const service::law_smile wild{.atm_variance = 0.04, .skew = -2.0, .curvature = 40.0};
    const auto slice = match_essvi_slice(wild, years);
    const double wing = 1.0 + std::abs(slice.rho);
    CHECK(std::abs(slice.rho) <= 0.99);
    CHECK(slice.psi * wing < 4.0);
    CHECK(slice.psi * slice.psi * wing <= 4.0 * slice.theta);

    // A smile that curves down holds rho at its bound and psi at what the skew needs.
    const service::law_smile frown{.atm_variance = 0.01, .skew = -0.1, .curvature = -5.0};
    const auto held = match_essvi_slice(frown, 1.0);
    CHECK(held.rho == Catch::Approx(-0.99));
    CHECK(held.psi > 0.0);

    // A flat smile holds psi at its floor.
    const auto flat = match_essvi_slice({.atm_variance = 0.01}, 1.0);
    CHECK(flat.rho == 0.0);
    CHECK(flat.psi == Catch::Approx(0.01 * std::sqrt(0.01)));
}

TEST_CASE("a surface does not start from a law the smile cannot read", "[latent_surface_start]") {
    auto rate = stressed;
    rate.backbone = 0.0;
    const auto refused = start_from_law(rate, ladder);
    REQUIRE_FALSE(refused);
    CHECK(refused.error().contains("backbone must be one"));
}

TEST_CASE("a law whose smile admits arbitrage starts held free of it, keeping its skew's sign",
          "[latent_surface_start]") {
    // A slow factor with a large volatility of variance and a strong correlation: the slices the
    // law gives cross the butterfly bound, so each gives up curvature, and with it skew.
    auto wild = flat_factor(0.04, 0.3, 4.0, -0.9);
    const auto start = start_from_law(wild, ladder);
    REQUIRE(start.has_value());
    CHECK(service::essvi_violations(*start).empty());
    auto law = service::surface_law::make(ladder);
    REQUIRE(law.has_value());
    REQUIRE(law->read(wild).has_value());
    for (std::size_t i = 0; i < ladder.size(); ++i) {
        const auto& held = start->expiries[i].slice;
        CHECK(held.rho < 0.0);
        CHECK(held.rho >= -service::essvi_rho_bound);
        const auto alone = match_essvi_slice(law->readings()[i].smile, ladder[i].years);
        CHECK(std::abs(held.rho * held.psi) <= std::abs(alone.rho * alone.psi) + 1e-12);
    }
}

namespace {

/// A two-factor spot: a fast factor above its long run and a slow one, both skewed down. The
/// scale moves the fast factor's variance, so the surfaces of a market each read their own.
domain::volatility_state two_factor_spot(double scale = 1.0) {
    return {.factors = {{{.variance = 0.02 * scale,
                          .long_run_variance = 0.01,
                          .reversion = 12.0,
                          .volatility_of_variance = 1.2,
                          .correlation = -0.4},
                         {.variance = 0.0,
                          .long_run_variance = 0.0,
                          .reversion = 0.5,
                          .volatility_of_variance = 0.3,
                          .correlation = -0.3}}},
            .factor_count = 2,
            .skewness = -0.3,
            .excess_kurtosis = 4.0};
}

/// The thirteen expiries an FX surface quotes, from one week to five years.
std::vector<latent_surface_expiry> fx_expiries() {
    std::vector<latent_surface_expiry> expiries;
    for (const double years : {1.0 / 52.0,
                               2.0 / 52.0,
                               1.0 / 12.0,
                               2.0 / 12.0,
                               0.25,
                               0.5,
                               0.75,
                               1.0,
                               1.5,
                               2.0,
                               3.0,
                               4.0,
                               5.0})
        expiries.push_back({.expiry_id = std::format("{:.3f}", years), .years = years});
    return expiries;
}

/// The largest gap, relative to the smile's size, between a surface's smiles and the smiles
/// each of its expiries is given alone.
double largest_gap_from_alone(const domain::volatility_state& state,
                              const service::surface_law& law,
                              std::span<const latent_surface_expiry> expiries) {
    double gap = 0.0;
    for (std::size_t j = 0; j < expiries.size(); ++j) {
        const auto alone = smile_from_law(state, expiries[j].years);
        REQUIRE(alone.has_value());
        const auto& read = law.readings()[j].smile;
        const double sigma = std::sqrt(alone->atm_variance);
        gap =
            std::max(gap, std::abs(read.atm_variance - alone->atm_variance) / alone->atm_variance);
        gap = std::max(gap,
                       std::abs(read.skew - alone->skew) / std::max(std::abs(alone->skew), 0.01));
        gap = std::max(gap,
                       std::abs(read.curvature - alone->curvature) /
                           std::max(std::abs(alone->curvature), 0.01 / sigma));
    }
    return gap;
}

/// The mean time of one read of a surface's law, in microseconds: the fastest of five runs.
double fastest_read(service::surface_law& law, const domain::volatility_state& state, int reads) {
    double best = std::numeric_limits<double>::infinity();
    for (int run = 0; run < 5; ++run) {
        const auto begin = std::chrono::steady_clock::now();
        for (int i = 0; i < reads; ++i)
            if (!law.read(state))
                return std::numeric_limits<double>::infinity();
        best = std::min(
            best,
            std::chrono::duration<double, std::micro>(std::chrono::steady_clock::now() - begin)
                    .count() /
                reads);
    }
    return best;
}

}

TEST_CASE("a surface's law gives each expiry the smile the law gives it alone",
          "[latent_surface_start]") {
    // The expiries share one grid, so a short expiry is read on fewer, finer steps than alone.
    // The gap is the trapezoids' and stays well inside a basis point of a 10% smile.
    const auto expiries = fx_expiries();
    for (const auto& state : {stressed, two_factor_spot(), flat_factor(0.04, 0.3, 4.0, -0.9)}) {
        auto law = service::surface_law::make(expiries);
        REQUIRE(law.has_value());
        REQUIRE(law->read(state).has_value());
        CHECK(largest_gap_from_alone(state, *law, expiries) < 1e-3);
        for (std::size_t j = 0; j < expiries.size(); ++j)
            CHECK(law->readings()[j].smile.atm_variance ==
                  Catch::Approx(forecast_variance(state, expiries[j].years)).epsilon(1e-14));
    }
}

TEST_CASE("a surface's law starts the surface start_from_law gives", "[latent_surface_start]") {
    const auto expiries = fx_expiries();
    auto law = service::surface_law::make(expiries);
    REQUIRE(law.has_value());
    REQUIRE(law->read(two_factor_spot()).has_value());
    const auto start = start_from_law(two_factor_spot(), expiries);
    REQUIRE(start.has_value());
    REQUIRE(start->expiries.size() == expiries.size());
    for (std::size_t j = 0; j < expiries.size(); ++j) {
        CHECK(start->expiries[j].expiry_id == expiries[j].expiry_id);
        CHECK(start->expiries[j].slice.theta == law->slices()[j].theta);
        CHECK(start->expiries[j].slice.rho == law->slices()[j].rho);
        CHECK(start->expiries[j].slice.psi == law->slices()[j].psi);
    }
    CHECK(service::essvi_violations(*start).empty());
}

TEST_CASE("a surface's law refuses expiries it cannot lay out", "[latent_surface_start]") {
    CHECK_FALSE(service::surface_law::make({}).has_value());
    const std::vector<latent_surface_expiry> backwards{{.expiry_id = "1Y", .years = 1.0},
                                                       {.expiry_id = "1M", .years = 1.0 / 12.0}};
    CHECK_FALSE(service::surface_law::make(backwards).has_value());
    const std::vector<latent_surface_expiry> now{{.expiry_id = "0D", .years = 0.0}};
    CHECK_FALSE(service::surface_law::make(now).has_value());
    auto law = service::surface_law::make(ladder);
    REQUIRE(law.has_value());
    auto rate = stressed;
    rate.backbone = 0.0;
    const auto refused = law->read(rate);
    REQUIRE_FALSE(refused);
    CHECK(refused.error().contains("backbone must be one"));
}

TEST_CASE("reading a surface's law allocates nothing", "[latent_surface_start]") {
    auto law = service::surface_law::make(fx_expiries());
    REQUIRE(law.has_value());
    bool read = true;
    const auto before = counted_allocations;
    for (int i = 0; i < 20; ++i)
        read = law->read(two_factor_spot(0.5 + 0.1 * i)).has_value() && read;
    const auto allocations = counted_allocations - before;
    CHECK(read);
    CHECK(allocations == 0);
}

/*
 * The loop ticks every feed on one thread, so a tick that takes a millisecond delays each tick
 * due behind it by a millisecond. A millisecond is taken as the budget of one tick, and the law
 * of one surface may take a tenth of it. The bound is a tenth of the 354 microseconds the law
 * took before it shared a grid between its expiries, so the per-expiry law fails it. A build
 * that is not optimised, or that runs under a sanitizer, has another cost, which was not
 * measured, so the case is skipped there.
 */
TEST_CASE("one surface's law stays inside its share of a tick", "[latent_surface_start][cost]") {
    if (!build_is_optimised)
        SKIP("the bound holds for an optimised build with no sanitizer");
    constexpr double tick_budget_microseconds = 1000.0;
    constexpr double law_share = 0.1;
    auto law = service::surface_law::make(fx_expiries());
    REQUIRE(law.has_value());
    CHECK(fastest_read(*law, two_factor_spot(), 200) < tick_budget_microseconds * law_share);
}

TEST_CASE("the law every surface follows is measured against a tick",
          "[.benchmark][latent_surface_start]") {
    // The system tenant quotes fourteen FX surfaces of thirteen expiries; a market ten times its
    // size quotes 140. Each surface reads its own state.
    const auto expiries = fx_expiries();
    for (const std::size_t surfaces : {std::size_t{1}, std::size_t{14}, std::size_t{140}}) {
        std::vector<service::surface_law> laws;
        std::vector<domain::volatility_state> states;
        for (std::size_t s = 0; s < surfaces; ++s) {
            laws.push_back(*service::surface_law::make(expiries));
            states.push_back(two_factor_spot(0.5 + static_cast<double>(s) / surfaces));
        }
        std::vector<double> samples;
        for (int run = 0; run < 5; ++run) {
            constexpr int rounds = 200;
            const auto begin = std::chrono::steady_clock::now();
            for (int r = 0; r < rounds; ++r)
                for (std::size_t s = 0; s < surfaces; ++s)
                    REQUIRE(laws[s].read(states[s]));
            samples.push_back(
                std::chrono::duration<double, std::micro>(std::chrono::steady_clock::now() - begin)
                    .count() /
                rounds);
        }
        std::ranges::sort(samples);
        std::cout << "follow: surface_law, " << surfaces
                  << " surface(s) of 13 expiries, 2 factors: " << "every smile median "
                  << samples[2] << " us, " << samples[2] / surfaces << " us a surface ("
                  << samples.front() << "-" << samples.back() << "), 5 runs\n";
    }
    double gap = 0.0;
    for (const auto& state : {stressed, two_factor_spot(), flat_factor(0.04, 0.3, 4.0, -0.9)}) {
        auto law = service::surface_law::make(expiries);
        REQUIRE(law->read(state));
        gap = std::max(gap, largest_gap_from_alone(state, *law, expiries));
    }
    std::cout << "follow: largest gap from the law alone, relative: " << gap << "\n";
}

TEST_CASE("a reading of the law states the parts its smile adds up from",
          "[latent_surface_start]") {
    const auto expiries = fx_expiries();
    auto law = service::surface_law::make(expiries);
    REQUIRE(law.has_value());
    REQUIRE(law->read(two_factor_spot()).has_value());
    for (std::size_t j = 0; j < expiries.size(); ++j) {
        const auto& r = law->readings()[j];
        const double years = expiries[j].years;
        const double sigma = std::sqrt(r.smile.atm_variance);
        CHECK(r.smile.skew ==
              Catch::Approx(r.expansion_skew + r.skewness / (6.0 * std::sqrt(years))));
        CHECK(r.smile.curvature ==
              Catch::Approx(r.expansion_curvature + r.excess_kurtosis / (24.0 * sigma * years)));
        CHECK(r.held.theta == law->slices()[j].theta);
        CHECK(r.held.rho == law->slices()[j].rho);
        CHECK(r.held.psi == law->slices()[j].psi);
    }
}

TEST_CASE("a reading names every bound that shaped its slice", "[latent_surface_start]") {
    using service::held_by;
    using service::law_bound;
    const auto expiries = fx_expiries();

    // A slow factor with a large volatility of variance: the slices cross the butterfly bound,
    // and a reading that kept less curvature than it matched says which bound took it.
    auto law = service::surface_law::make(expiries);
    REQUIRE(law.has_value());
    REQUIRE(law->read(flat_factor(0.04, 0.3, 4.0, -0.9)).has_value());
    bool any_butterfly = false;
    for (const auto& r : law->readings()) {
        const bool gave_up = r.held.psi < r.matched.psi * (1.0 - 1e-9);
        CHECK(gave_up == (held_by(r.held_by, law_bound::butterfly) ||
                          held_by(r.held_by, law_bound::calendar)));
        any_butterfly = any_butterfly || held_by(r.held_by, law_bound::butterfly);
        if (r.held_by == 0) {
            CHECK(r.held.psi == Catch::Approx(r.matched.psi));
            CHECK(r.held.rho == Catch::Approx(r.matched.rho));
        }
    }
    CHECK(any_butterfly);

    // An excess kurtosis far outside the Gram-Charlier region is held inside it at a short
    // expiry, whose days carry most of it.
    auto fat = two_factor_spot();
    fat.excess_kurtosis = 400.0;
    REQUIRE(law->read(fat).has_value());
    CHECK(held_by(law->readings().front().held_by, law_bound::gram_charlier));
    CHECK(law->readings().front().excess_kurtosis <= math::gram_charlier_most_excess_kurtosis);

    // A calm, flat law is held by nothing.
    REQUIRE(law->read(flat_factor(0.01, 2.0, 0.2, -0.2)).has_value());
    CHECK(law->readings().back().held_by == 0);

    // A law with no smile at all is lifted to the floor on psi, and nothing else acts on it.
    REQUIRE(law->read(flat_factor(0.01, 2.0, 0.0, 0.0)).has_value());
    for (const auto& r : law->readings()) {
        CHECK(held_by(r.held_by, law_bound::psi_floor));
        CHECK_FALSE(held_by(r.held_by, law_bound::butterfly));
        CHECK(r.held.psi == Catch::Approx(service::essvi_psi_floor * std::sqrt(r.held.theta)));
    }
}

TEST_CASE("the law states every setting it reads, and the bound each acts through",
          "[latent_surface_start]") {
    using service::law_bound;
    const auto settings = service::smile_law_settings();
    std::set<std::string_view> names;
    std::uint8_t bounds = 0;
    for (const auto& s : settings) {
        CHECK(names.insert(s.name).second);
        CHECK_FALSE(s.set_in.empty());
        CHECK(std::isfinite(s.value));
        bounds |= s.bound;
    }
    const auto value_of = [&](std::string_view name) {
        return std::ranges::find(settings, name, &service::smile_law_setting::name)->value;
    };
    CHECK(value_of("rho_bound") == service::essvi_rho_bound);
    CHECK(value_of("psi_floor") == service::essvi_psi_floor);
    CHECK(value_of("butterfly_margin") == service::essvi_butterfly_margin);
    CHECK(value_of("most_excess_kurtosis") == math::gram_charlier_most_excess_kurtosis);
    CHECK(value_of("days_per_year") == domain::volatility_days_per_year);
    CHECK(value_of("expansion_steps") == 512.0);
    // Every bound but the curvature floor, which no setting moves, is set by a setting.
    for (const auto b : {law_bound::gram_charlier,
                         law_bound::rho_bound,
                         law_bound::psi_floor,
                         law_bound::butterfly,
                         law_bound::calendar})
        CHECK((bounds & static_cast<std::uint8_t>(b)) != 0);
    CHECK((bounds & static_cast<std::uint8_t>(law_bound::curvature_floor)) == 0);
}
