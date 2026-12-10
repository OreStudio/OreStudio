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
#include "ores.analytics.quant/math/fx_smile_quotes.hpp"
#include "ores.analytics.quant/math/latent_surface_correlation.hpp"
#include "ores.analytics.quant/service/fx_vol_surface_quotes.hpp"
#include "ores.analytics.quant/service/latent_surface_generator.hpp"
#include <catch2/catch_approx.hpp>
#include <catch2/catch_test_macros.hpp>
#include <cmath>
#include <cstddef>
#include <limits>
#include <numbers>
#include <random>
#include <string>
#include <vector>

using namespace ores::analytics::quant::math;
using namespace ores::analytics::quant::service;

namespace {

const fx_market eur_usd{.spot = 1.0842, .domestic_discount = 0.9752, .foreign_discount = 0.9851};
const fx_quote_convention eur_usd_convention{.atm = fx_atm_type::delta_neutral,
                                             .delta = fx_delta_type::spot,
                                             .favour = fx_risk_reversal_favour::call,
                                             .butterfly = fx_butterfly_style::smile};
constexpr double one_day = 1.0 / 252.0;

/// A EUR/USD surface from 1W to 1Y, ATM near 7% and rising to 8%, with a light put skew.
ssvi_parameters start_surface() {
    ssvi_parameters p;
    p.rho = -0.1;
    p.eta = 0.8;
    p.gamma = 0.5;
    const std::vector<std::pair<const char*, double>> expiries{
        {"1W", 7.0 / 365.0}, {"1M", 1.0 / 12.0}, {"3M", 0.25}, {"6M", 0.5}, {"1Y", 1.0}};
    double vol = 0.070;
    for (const auto& [id, years] : expiries) {
        p.expiries.push_back(
            {.expiry_id = id, .years = years, .atm_total_variance = vol * vol * years});
        vol += 0.0025;
    }
    return p;
}

/// Spot moves the ATM level by 0.3 and the skew by -0.4; neighbouring segments move together.
latent_surface_dynamics dynamics_for(std::size_t segments) {
    latent_surface_dynamics d;
    d.variance_reversion.assign(segments, 2.0);
    d.variance_volatility.assign(segments, 0.08);
    d.skew_reversion = 3.0;
    d.skew_volatility = 0.6;
    d.curvature_reversion = 3.0;
    d.curvature_volatility = 0.4;
    const auto n = static_cast<Eigen::Index>(segments + 3);
    d.correlation = Eigen::MatrixXd::Identity(n, n);
    for (Eigen::Index i = 1; i <= static_cast<Eigen::Index>(segments); ++i) {
        d.correlation(0, i) = d.correlation(i, 0) = 0.3;
        for (Eigen::Index j = 1; j < i; ++j)
            d.correlation(i, j) = d.correlation(j, i) = std::pow(0.9, static_cast<double>(i - j));
    }
    d.correlation(0, n - 2) = d.correlation(n - 2, 0) = -0.4;
    return d;
}

latent_surface_generator make_generator() {
    const auto start = start_surface();
    auto g = latent_surface_generator::make(start, dynamics_for(start.expiries.size()), one_day);
    REQUIRE(g);
    return std::move(*g);
}

rng_stream stream_of(std::uint64_t series) {
    return rng_stream(
        stream_key{.run_seed = 42, .series = series, .purpose = draw_purpose::market});
}

double correlation_of(const std::vector<double>& x, const std::vector<double>& y) {
    const auto n = static_cast<double>(x.size());
    double mx = 0.0, my = 0.0;
    for (std::size_t i = 0; i < x.size(); ++i) {
        mx += x[i] / n;
        my += y[i] / n;
    }
    double sxy = 0.0, sxx = 0.0, syy = 0.0;
    for (std::size_t i = 0; i < x.size(); ++i) {
        sxy += (x[i] - mx) * (y[i] - my);
        sxx += (x[i] - mx) * (x[i] - mx);
        syy += (y[i] - my) * (y[i] - my);
    }
    return sxy / std::sqrt(sxx * syy);
}

}

TEST_CASE("the generator starts at the surface it is given, with gamma one half",
          "[latent_surface_generator]") {
    const auto start = start_surface();
    const auto g = make_generator();
    const auto& s = g.surface();
    CHECK(s.rho == Catch::Approx(start.rho));
    CHECK(s.eta == Catch::Approx(start.eta));
    CHECK(s.gamma == 0.5);
    REQUIRE(s.expiries.size() == start.expiries.size());
    for (std::size_t i = 0; i < s.expiries.size(); ++i)
        CHECK(s.expiries[i].atm_total_variance ==
              Catch::Approx(start.expiries[i].atm_total_variance));
}

TEST_CASE("every surface the generator emits is free of static arbitrage",
          "[latent_surface_generator]") {
    auto g = make_generator();
    auto spot = stream_of(1);
    auto factors = stream_of(2);
    std::normal_distribution<double> normal;
    for (int step = 0; step < 5000; ++step) {
        const auto& s = g.step(normal(spot), factors);
        REQUIRE(ssvi_violations(s).empty());
        REQUIRE(std::abs(s.rho) < 1.0);
        REQUIRE(s.eta > 0.0);
        REQUIRE(s.eta < std::sqrt(2.0));
        REQUIRE(s.expiries.back().atm_total_variance < 2.0);
        for (std::size_t i = 1; i < s.expiries.size(); ++i)
            REQUIRE(s.expiries[i].atm_total_variance > s.expiries[i - 1].atm_total_variance);
    }
}

TEST_CASE("the surface moves with spot by the configured correlation",
          "[latent_surface_generator]") {
    auto g = make_generator();
    auto spot = stream_of(3);
    auto factors = stream_of(4);
    std::normal_distribution<double> normal;
    std::vector<double> shocks, level_moves, skew_moves;
    double theta = g.surface().expiries.front().atm_total_variance;
    double rho = g.surface().rho;
    for (int step = 0; step < 20000; ++step) {
        const double z = normal(spot);
        const auto& s = g.step(z, factors);
        shocks.push_back(z);
        level_moves.push_back(s.expiries.front().atm_total_variance - theta);
        skew_moves.push_back(s.rho - rho);
        theta = s.expiries.front().atm_total_variance;
        rho = s.rho;
    }
    CHECK(correlation_of(shocks, level_moves) == Catch::Approx(0.3).margin(0.03));
    CHECK(correlation_of(shocks, skew_moves) == Catch::Approx(-0.4).margin(0.03));
}

TEST_CASE("the generator refuses a start or dynamics it cannot hold",
          "[latent_surface_generator]") {
    const auto start = start_surface();
    const auto d = dynamics_for(start.expiries.size());

    auto flat = start;
    flat.expiries[2].atm_total_variance = flat.expiries[1].atm_total_variance;
    CHECK(!latent_surface_generator::make(flat, d, one_day));

    auto steep = start;
    steep.eta = 1.5;
    CHECK(!latent_surface_generator::make(steep, d, one_day));

    auto short_dynamics = d;
    short_dynamics.variance_reversion.pop_back();
    CHECK(!latent_surface_generator::make(start, short_dynamics, one_day));

    auto not_definite = d;
    not_definite.correlation(0, 1) = not_definite.correlation(1, 0) = 0.99;
    not_definite.correlation(0, 2) = not_definite.correlation(2, 0) = -0.99;
    CHECK(!latent_surface_generator::make(start, not_definite, one_day));

    CHECK(!latent_surface_generator::make(start, d, 0.0));
}

TEST_CASE("the clean quotes of a surface calibrate back to it", "[latent_surface_generator]") {
    const auto surface = make_generator().surface();
    const std::vector<double> deltas{0.25, 0.10};
    std::vector<fx_vol_slice_market> markets;
    for (const auto& e : surface.expiries)
        markets.push_back(
            {.expiry_id = e.expiry_id, .market = eur_usd, .convention = eur_usd_convention});
    const auto quotes = fx_vol_surface_quotes(surface, markets, deltas);
    REQUIRE(quotes);

    ssvi_request request;
    for (std::size_t i = 0; i < quotes->size(); ++i) {
        const auto& q = (*quotes)[i];
        ssvi_expiry_quotes e{.expiry_id = q.expiry_id,
                             .years = surface.expiries[i].years,
                             .market = eur_usd,
                             .convention = eur_usd_convention,
                             .pillars = {}};
        e.pillars.push_back({.point_id = q.expiry_id + " ATM",
                             .kind = ssvi_quote_kind::atm,
                             .contributions = {{.volatility = q.atm}}});
        for (std::size_t d = 0; d < deltas.size(); ++d) {
            e.pillars.push_back({.point_id = q.expiry_id + " RR",
                                 .kind = ssvi_quote_kind::risk_reversal,
                                 .delta = deltas[d],
                                 .contributions = {{.volatility = q.risk_reversals[d]}}});
            e.pillars.push_back({.point_id = q.expiry_id + " BF",
                                 .kind = ssvi_quote_kind::butterfly,
                                 .delta = deltas[d],
                                 .contributions = {{.volatility = q.butterflies[d]}}});
        }
        request.expiries.push_back(std::move(e));
    }
    request.pillar_tolerance = 1e-4;
    const auto fit = calibrate_ssvi(request);
    REQUIRE(fit);
    CHECK(fit->parameters.rho == Catch::Approx(surface.rho).margin(1e-3));
    for (std::size_t i = 0; i < surface.expiries.size(); ++i)
        CHECK(fit->parameters.expiries[i].atm_total_variance ==
              Catch::Approx(surface.expiries[i].atm_total_variance).epsilon(1e-3));
    for (const auto& p : fit->pillars)
        CHECK(std::abs(p.error) < 1e-4);
}

TEST_CASE("the clean contributor publishes the truth", "[latent_surface_generator]") {
    auto stream = stream_of(5);
    const contributor_noise_profile none{};
    for (const double clean : {0.071, -0.004, 0.0021}) {
        const auto seen = observe_contributor_point(clean, 0.25, 0.5, 0.07, none, stream);
        REQUIRE(seen.value);
        CHECK(*seen.value == clean);
        CHECK(!seen.stale);
    }
}

TEST_CASE("a noisy contributor differs from the truth by its profile",
          "[latent_surface_generator]") {
    const contributor_noise_profile profile{.noise = 0.002,
                                            .wing_widening = 0.0,
                                            .expiry_widening = 0.0,
                                            .quote_step = 0.0,
                                            .missing_probability = 0.1,
                                            .stale_probability = 0.0,
                                            .outlier_probability = 0.0,
                                            .outlier_size = 0.0,
                                            .bias = 0.001};
    auto stream = stream_of(6);
    constexpr int draws = 20000;
    int missing = 0;
    double sum = 0.0, sum_squares = 0.0;
    int seen = 0;
    for (int i = 0; i < draws; ++i) {
        const auto o = observe_contributor_point(0.07, 0.0, 1.0, std::nullopt, profile, stream);
        if (!o.value) {
            ++missing;
            continue;
        }
        const double error = *o.value - 0.07;
        sum += error;
        sum_squares += error * error;
        ++seen;
    }
    const double mean = sum / seen;
    const double spread = std::sqrt(sum_squares / seen - mean * mean);
    CHECK(mean == Catch::Approx(profile.bias).margin(0.0001));
    CHECK(spread == Catch::Approx(profile.noise).epsilon(0.05));
    CHECK(static_cast<double>(missing) / draws == Catch::Approx(0.1).margin(0.01));
}

TEST_CASE("a stale point repeats the contributor's last value, and a quote is rounded to its step",
          "[latent_surface_generator]") {
    auto stream = stream_of(7);
    const contributor_noise_profile stale{.stale_probability = 1.0};
    const auto repeated = observe_contributor_point(0.07, 0.0, 1.0, 0.068, stale, stream);
    REQUIRE(repeated.value);
    CHECK(*repeated.value == 0.068);
    CHECK(repeated.stale);

    const contributor_noise_profile stepped{.noise = 0.003, .quote_step = 0.0005};
    for (int i = 0; i < 100; ++i) {
        const auto o = observe_contributor_point(0.07, 0.25, 1.0, std::nullopt, stepped, stream);
        REQUIRE(o.value);
        const double steps = *o.value / 0.0005;
        CHECK(steps == Catch::Approx(std::round(steps)).margin(1e-9));
    }
}

TEST_CASE("one seed gives one contributor path", "[latent_surface_generator]") {
    const contributor_noise_profile profile{.noise = 0.002, .missing_probability = 0.2};
    auto a = stream_of(8);
    auto b = stream_of(8);
    for (int i = 0; i < 50; ++i)
        CHECK(observe_contributor_point(0.07, 0.4, 2.0, 0.07, profile, a).value ==
              observe_contributor_point(0.07, 0.4, 2.0, 0.07, profile, b).value);
}

TEST_CASE("the generator refuses dynamics that are not numbers", "[latent_surface_generator]") {
    const auto start = start_surface();
    const auto nan = std::numeric_limits<double>::quiet_NaN();

    auto reversion = dynamics_for(start.expiries.size());
    reversion.variance_reversion[1] = nan;
    CHECK(!latent_surface_generator::make(start, reversion, one_day));

    auto skew = dynamics_for(start.expiries.size());
    skew.skew_volatility = nan;
    CHECK(!latent_surface_generator::make(start, skew, one_day));

    auto correlation = dynamics_for(start.expiries.size());
    correlation.correlation(1, 2) = correlation.correlation(2, 1) = nan;
    CHECK(!latent_surface_generator::make(start, correlation, one_day));
}

TEST_CASE("a noise profile outside its bounds is refused", "[latent_surface_generator]") {
    CHECK(!contributor_noise_profile_error(contributor_noise_profile{}));
    CHECK(!contributor_noise_profile_error(
        contributor_noise_profile{.noise = 0.002, .bias = -0.001}));
    CHECK(contributor_noise_profile_error(contributor_noise_profile{.missing_probability = 1.5}));
    CHECK(contributor_noise_profile_error(contributor_noise_profile{.stale_probability = -0.1}));
    CHECK(contributor_noise_profile_error(contributor_noise_profile{.noise = -0.001}));
    CHECK(contributor_noise_profile_error(
        contributor_noise_profile{.quote_step = std::numeric_limits<double>::quiet_NaN()}));
}

TEST_CASE("a change to one field of a profile does not move a later point's draws",
          "[latent_surface_generator]") {
    const contributor_noise_profile often_missing{.noise = 0.002, .missing_probability = 0.9};
    const contributor_noise_profile never_missing{.noise = 0.002};
    auto a = stream_of(9);
    auto b = stream_of(9);
    for (int i = 0; i < 50; ++i) {
        (void)observe_contributor_point(0.07, 0.25, 0.5, 0.07, often_missing, a);
        (void)observe_contributor_point(0.07, 0.25, 0.5, 0.07, never_missing, b);
    }
    CHECK(a() == b());
}

TEST_CASE("the three numbers a feed states give the correlation the generator uses",
          "[latent_surface_generator]") {
    // Five segments and the numbers the EUR/USD feed states: spot moves the level by
    // 0.3 and the skew by -0.4, and neighbouring segments move together at 0.9.
    const auto built = latent_surface_correlation(5, 0.3, -0.4, 0.9);
    REQUIRE(built);
    const Eigen::MatrixXd expected = dynamics_for(5).correlation;
    REQUIRE(built->rows() == expected.rows());
    for (Eigen::Index i = 0; i < expected.rows(); ++i)
        for (Eigen::Index j = 0; j < expected.cols(); ++j)
            CHECK((*built)(i, j) == Catch::Approx(expected(i, j)).margin(1e-15));

    // The order is spot, the segments in expiry order, the skew, then the curvature.
    CHECK((*built)(0, 0) == 1.0);
    CHECK((*built)(0, 1) == 0.3);
    CHECK((*built)(0, 5) == 0.3);
    CHECK((*built)(0, 6) == -0.4);
    CHECK((*built)(0, 7) == 0.0);
    CHECK((*built)(1, 2) == 0.9);
    CHECK((*built)(1, 3) == Catch::Approx(0.81));
    CHECK((*built)(1, 5) == Catch::Approx(std::pow(0.9, 4.0)));
    CHECK((*built)(6, 7) == 0.0);
}

TEST_CASE("a correlation outside (-1, 1) is refused, and so is a surface with no segment",
          "[latent_surface_generator]") {
    CHECK(latent_surface_correlation(3, 1.0, 0.0, 0.5).has_value() == false);
    CHECK(latent_surface_correlation(3, 0.0, -1.0, 0.5).has_value() == false);
    CHECK(latent_surface_correlation(3, 0.0, 0.0, 1.0).has_value() == false);
    CHECK(latent_surface_correlation(3, 0.0, 0.0, std::nan("")).has_value() == false);
    CHECK(latent_surface_correlation(0, 0.0, 0.0, 0.5).has_value() == false);
}

TEST_CASE("three numbers that do not describe a correlation are refused, never projected",
          "[latent_surface_generator]") {
    // Spot would have to move with every segment at 0.99 while the segments themselves
    // move at 0.99, which no set of standard normals can do.
    const auto refused = latent_surface_correlation(30, 0.99, 0.0, 0.99);
    REQUIRE_FALSE(refused);
    CHECK(refused.error().find("not positive definite") != std::string::npos);
    // The same correlation with fewer segments is a correlation, so the refusal is not
    // a blanket ban on a large number.
    CHECK(latent_surface_correlation(2, 0.6, 0.0, 0.6).has_value());
}

TEST_CASE("a generator given the identity takes its normals already correlated",
          "[latent_surface_generator]") {
    // The latent market correlates the shocks, so the generator must not do it again: with
    // the identity for its matrix the driver walks by exactly the normal it is handed.
    const auto start = start_surface();
    const std::size_t segments = start.expiries.size();
    auto d = dynamics_for(segments);
    const auto size = static_cast<Eigen::Index>(segments + 3);
    d.correlation = Eigen::MatrixXd::Identity(size, size);
    d.skew_reversion = 0.0;
    d.curvature_reversion = 0.0;

    auto g = latent_surface_generator::make(start, d, one_day);
    REQUIRE(g);
    std::vector<double> normals(segments + 2, 0.0);
    normals[segments] = 1.5;
    normals[segments + 1] = -0.5;
    const auto& stepped = g->step(0.0, normals);

    const double skew =
        std::tanh(std::atanh(start.rho) + d.skew_volatility * std::sqrt(one_day) * 1.5);
    CHECK(stepped.rho == Catch::Approx(skew).margin(1e-14));

    const double curvature_start = -std::log(std::numbers::sqrt2 / start.eta - 1.0);
    const double curvature_driver =
        curvature_start + d.curvature_volatility * std::sqrt(one_day) * -0.5;
    const double eta = std::numbers::sqrt2 / (1.0 + std::exp(-curvature_driver));
    CHECK(stepped.eta == Catch::Approx(eta).margin(1e-14));

    // Nothing is left for spot's shock to move, so it no longer reaches the surface.
    auto other = latent_surface_generator::make(start, d, one_day);
    REQUIRE(other);
    CHECK(other->step(9.0, normals).rho == Catch::Approx(stepped.rho).margin(1e-14));
}

TEST_CASE("a surface moves with its levels and keeps its own deviation from them",
          "[latent_surface_generator]") {
    auto g = make_generator();
    const auto start = start_surface();
    const std::vector<double> still(g.factor_count(), 0.0);

    std::vector<double> stressed;
    for (const auto& e : start.expiries)
        stressed.push_back(4.0 * e.atm_total_variance);
    REQUIRE(g.move_levels(stressed));
    g.step(0.0, still);
    for (std::size_t i = 0; i < stressed.size(); ++i)
        CHECK(g.surface().expiries[i].atm_total_variance == Catch::Approx(stressed[i]));

    std::vector<double> calm;
    for (const auto& e : start.expiries)
        calm.push_back(e.atm_total_variance);
    REQUIRE(g.move_levels(calm));
    g.step(0.0, still);
    for (std::size_t i = 0; i < calm.size(); ++i)
        CHECK(g.surface().expiries[i].atm_total_variance == Catch::Approx(calm[i]));

    auto spot = stream_of(5);
    auto factors = stream_of(6);
    std::normal_distribution<double> normal;
    for (int step = 0; step < 60; ++step)
        g.step(normal(spot), factors);
    const double before = g.surface().expiries.back().atm_total_variance;
    REQUIRE(before != Catch::Approx(calm.back()).epsilon(1e-3));
    std::vector<double> doubled;
    for (const double c : calm)
        doubled.push_back(2.0 * c);
    REQUIRE(g.move_levels(doubled));
    g.step(0.0, still);
    CHECK(g.surface().expiries.back().atm_total_variance ==
          Catch::Approx(2.0 * before).epsilon(0.01));
}

TEST_CASE("a surface moved to levels it cannot hold is refused", "[latent_surface_generator]") {
    auto g = make_generator();
    const std::vector<double> short_list{0.01};
    CHECK_FALSE(g.move_levels(short_list));
    const std::vector<double> falling{0.05, 0.04, 0.06, 0.07, 0.08};
    CHECK_FALSE(g.move_levels(falling));
}

TEST_CASE("a surface stressed far above its start stays free of static arbitrage",
          "[latent_surface_generator]") {
    auto g = make_generator();
    std::vector<double> extreme;
    for (const auto& e : start_surface().expiries)
        extreme.push_back(16.0 * e.years);
    REQUIRE(g.move_levels(extreme));
    auto spot = stream_of(3);
    auto factors = stream_of(4);
    std::normal_distribution<double> normal;
    for (int step = 0; step < 5000; ++step) {
        const auto& s = g.step(normal(spot), factors);
        REQUIRE(ssvi_violations(s).empty());
    }
    CHECK(g.surface().expiries.back().atm_total_variance > 8.0);
}
