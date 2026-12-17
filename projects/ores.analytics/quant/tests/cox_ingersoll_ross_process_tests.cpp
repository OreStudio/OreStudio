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
#include "ores.analytics.quant/service/processes/cox_ingersoll_ross_process.hpp"
#include "price_stream.hpp"
#include <algorithm>
#include <catch2/catch_approx.hpp>
#include <catch2/catch_test_macros.hpp>
#include <cmath>
#include <numeric>
#include <stdexcept>
#include <vector>

using ores::analytics::quant::service::cox_ingersoll_ross_process;

TEST_CASE("cox_ingersoll_ross_process reports the initial rate before any next() call",
          "[cox_ingersoll_ross_process]") {
    cox_ingersoll_ross_process p(0.3, 0.03, 0.05, 0.03, price_stream(42));
    CHECK(p.current() == 0.03);
}

TEST_CASE("cox_ingersoll_ross_process next() updates and returns the same value as current()",
          "[cox_ingersoll_ross_process]") {
    cox_ingersoll_ross_process p(0.3, 0.03, 0.05, 0.03, price_stream(42));
    const double n = p.next();
    CHECK(n == p.current());
}

TEST_CASE("cox_ingersoll_ross_process is deterministic for a fixed seed",
          "[cox_ingersoll_ross_process]") {
    cox_ingersoll_ross_process a(0.5, 0.04, 0.1, 0.05, price_stream(7));
    cox_ingersoll_ross_process b(0.5, 0.04, 0.1, 0.05, price_stream(7));

    for (int i = 0; i < 20; ++i)
        CHECK(a.next() == b.next());
}

TEST_CASE("cox_ingersoll_ross_process never produces a negative rate over a long run",
          "[cox_ingersoll_ross_process]") {
    // Feller condition satisfied (2*kappa*theta = 0.06 >= sigma^2 = 0.04):
    // rate should stay strictly positive.
    cox_ingersoll_ross_process p(0.6, 0.05, 0.2, 0.05, price_stream(321));
    for (int i = 0; i < 5000; ++i)
        CHECK(p.next() >= 0.0);
}

TEST_CASE(
    "cox_ingersoll_ross_process never produces a negative rate even when the Feller condition is "
    "violated",
    "[cox_ingersoll_ross_process]") {
    // 2*kappa*theta = 0.02 < sigma^2 = 0.25: the process can touch zero,
    // but the exact simulation must never go negative.
    cox_ingersoll_ross_process p(0.1, 0.1, 0.5, 0.05, price_stream(321));
    for (int i = 0; i < 5000; ++i)
        CHECK(p.next() >= 0.0);
}

TEST_CASE("cox_ingersoll_ross_process mean-reverts toward theta over a long run (statistical)",
          "[cox_ingersoll_ross_process]") {
    cox_ingersoll_ross_process p(0.6, 0.05, 0.1, 0.1, price_stream(123));
    std::vector<double> tail;
    for (int i = 0; i < 8000; ++i) {
        const double v = p.next();
        if (i >= 7000)
            tail.push_back(v);
    }
    const double mean = std::accumulate(tail.begin(), tail.end(), 0.0) / tail.size();
    CHECK(mean == Catch::Approx(0.05).margin(0.02));
}

TEST_CASE(
    "cox_ingersoll_ross_process with zero volatility follows the deterministic mean-reversion ODE "
    "exactly",
    "[cox_ingersoll_ross_process]") {
    cox_ingersoll_ross_process p(0.5, 0.03, 0.0, 0.08, price_stream(42));
    double prev = 0.08;
    for (int i = 0; i < 50; ++i) {
        const double next = p.next();
        CHECK(next <= prev);
        CHECK(next >= 0.03);
        prev = next;
    }
    CHECK(prev == Catch::Approx(0.03).margin(1e-6));
}

TEST_CASE("cox_ingersoll_ross_process handles a zero initial rate without producing NaN",
          "[cox_ingersoll_ross_process]") {
    // lambda (non-centrality) is exactly 0 when r_t == 0 -- must not divide
    // by zero or otherwise misbehave.
    cox_ingersoll_ross_process p(0.3, 0.03, 0.05, 0.0, price_stream(55));
    for (int i = 0; i < 100; ++i) {
        const double v = p.next();
        CHECK(v >= 0.0);
        CHECK_FALSE(std::isnan(v));
    }
}

TEST_CASE("cox_ingersoll_ross_process discount_factor(0) is exactly 1",
          "[cox_ingersoll_ross_process]") {
    cox_ingersoll_ross_process p(0.3, 0.03, 0.05, 0.03, price_stream(42));
    CHECK(p.discount_factor(0) == 1.0);
}

TEST_CASE("cox_ingersoll_ross_process discount_factor decreases monotonically with maturity",
          "[cox_ingersoll_ross_process]") {
    cox_ingersoll_ross_process p(0.3, 0.03, 0.05, 0.03, price_stream(42));
    double prev = 1.0;
    for (std::size_t t = 1; t <= 20; ++t) {
        const double df = p.discount_factor(t);
        CHECK(df < prev);
        CHECK(df > 0.0);
        prev = df;
    }
}

TEST_CASE(
    "cox_ingersoll_ross_process discount_factor with zero volatility matches the deterministic "
    "closed form",
    "[cox_ingersoll_ross_process]") {
    cox_ingersoll_ross_process p(0.5, 0.03, 0.0, 0.05, price_stream(42));
    // r(s) = theta + (r0-theta)*e^{-kappa*s}; integral over [0,tau] has a
    // simple closed form -- recomputed independently here as an oracle.
    const double kappa = 0.5, theta = 0.03, r0 = 0.05;
    for (std::size_t t = 1; t <= 10; ++t) {
        const double tau = static_cast<double>(t);
        const double integral = theta * tau + (r0 - theta) * (1.0 - std::exp(-kappa * tau)) / kappa;
        CHECK(p.discount_factor(t) == Catch::Approx(std::exp(-integral)));
    }
}

TEST_CASE(
    "cox_ingersoll_ross_process discount_factor stays finite and in (0, 1] for long maturities",
    "[cox_ingersoll_ross_process]") {
    // Regression test: the un-normalised textbook formula computes
    // exp(gamma*tau) directly, which overflows to +inf once gamma*tau
    // exceeds ~709 -- e.g. gamma around 0.3 with tau in the thousands
    // (a realistic daily-tick 10Y+ tenor) -- collapsing the result to
    // NaN instead of a valid price.
    cox_ingersoll_ross_process p(0.3, 0.03, 0.05, 0.03, price_stream(42));
    for (const std::size_t t : {100, 1000, 5000, 10000}) {
        const double df = p.discount_factor(t);
        CHECK(std::isfinite(df));
        CHECK(df > 0.0);
        CHECK(df <= 1.0);
    }
}

TEST_CASE("cox_ingersoll_ross_process rejects non-positive kappa", "[cox_ingersoll_ross_process]") {
    CHECK_THROWS_AS(cox_ingersoll_ross_process(0.0, 0.03, 0.05, 0.03, price_stream(42)),
                    std::invalid_argument);
    CHECK_THROWS_AS(cox_ingersoll_ross_process(-0.1, 0.03, 0.05, 0.03, price_stream(42)),
                    std::invalid_argument);
}

TEST_CASE("cox_ingersoll_ross_process rejects non-positive theta", "[cox_ingersoll_ross_process]") {
    CHECK_THROWS_AS(cox_ingersoll_ross_process(0.3, 0.0, 0.05, 0.03, price_stream(42)),
                    std::invalid_argument);
    CHECK_THROWS_AS(cox_ingersoll_ross_process(0.3, -0.01, 0.05, 0.03, price_stream(42)),
                    std::invalid_argument);
}

TEST_CASE("cox_ingersoll_ross_process rejects negative sigma", "[cox_ingersoll_ross_process]") {
    CHECK_THROWS_AS(cox_ingersoll_ross_process(0.3, 0.03, -0.01, 0.03, price_stream(42)),
                    std::invalid_argument);
}

TEST_CASE("cox_ingersoll_ross_process rejects a negative initial rate",
          "[cox_ingersoll_ross_process]") {
    CHECK_THROWS_AS(cox_ingersoll_ross_process(0.3, 0.03, 0.05, -0.001, price_stream(42)),
                    std::invalid_argument);
}

TEST_CASE("cox_ingersoll_ross_process accepts a zero initial rate",
          "[cox_ingersoll_ross_process]") {
    CHECK_NOTHROW(cox_ingersoll_ross_process(0.3, 0.03, 0.05, 0.0, price_stream(42)));
}

// -- dt (year-fraction per tick) coverage --------------------------------

TEST_CASE("cox_ingersoll_ross_process default dt is exactly today's un-scaled behaviour",
          "[cox_ingersoll_ross_process][dt]") {
    cox_ingersoll_ross_process implicit(0.5, 0.04, 0.1, 0.05, price_stream(7));
    cox_ingersoll_ross_process explicit_default(0.5, 0.04, 0.1, 0.05, price_stream(7), 1.0);

    for (int i = 0; i < 20; ++i)
        CHECK(implicit.next() == explicit_default.next());
    for (std::size_t t = 0; t <= 10; ++t)
        CHECK(implicit.discount_factor(t) == explicit_default.discount_factor(t));
}

TEST_CASE(
    "cox_ingersoll_ross_process discount_factor with zero volatility reproduces the deterministic "
    "closed form across a dt sweep",
    "[cox_ingersoll_ross_process][dt]") {
    // Extends the existing "matches the deterministic closed form" test
    // (tau == raw ticks_ahead, dt == 1 implicitly) to a dt sweep, using the
    // same independently-recomputed oracle with tau = ticks_ahead * dt.
    const double kappa = 0.5, theta = 0.03, r0 = 0.05;
    for (const double dt : {1.0, 1.0 / 365.0, 1.0 / (365.0 * 24.0)}) {
        cox_ingersoll_ross_process p(kappa, theta, 0.0, r0, price_stream(42), dt);
        for (const std::size_t t : {std::size_t{1}, std::size_t{10}, std::size_t{365}}) {
            const double tau = static_cast<double>(t) * dt;
            const double integral =
                theta * tau + (r0 - theta) * (1.0 - std::exp(-kappa * tau)) / kappa;
            CHECK(p.discount_factor(t) == Catch::Approx(std::exp(-integral)).epsilon(1e-9));
        }
    }
}

TEST_CASE(
    "cox_ingersoll_ross_process discount_factor converges to the closed-form CIR bond price as dt "
    "shrinks (zero volatility)",
    "[cox_ingersoll_ross_process][dt]") {
    // Same discretisation-convergence property as hull_white_process's
    // equivalent test: CIR's closed form is itself continuous-time exact
    // (unlike Hull-White's iterative recursion), so unlike Hull-White this
    // is really testing that tau = ticks_ahead*dt converges the *argument*
    // correctly, not a discretisation-error convergence -- with dt chosen
    // so that ticks_ahead*dt lands on the same T for every granularity,
    // the result should already match the closed form (near-)exactly at
    // every dt, not just in a limit.
    const double kappa = 0.5, theta = 0.03, r0 = 0.05;
    const double T = 1.0;
    const double integral_closed = theta * T + (r0 - theta) * (1.0 - std::exp(-kappa * T)) / kappa;
    const double df_closed = std::exp(-integral_closed);

    for (const double dt : {1.0, 1.0 / 365.0, 1.0 / (365.0 * 24.0)}) {
        cox_ingersoll_ross_process p(kappa, theta, 0.0, r0, price_stream(42), dt);
        const auto ticks = static_cast<std::size_t>(std::lround(T / dt));
        CHECK(p.discount_factor(ticks) == Catch::Approx(df_closed).epsilon(1e-9));
    }
}

TEST_CASE(
    "cox_ingersoll_ross_process next_stochastic per-tick variance scales with dt (statistical)",
    "[cox_ingersoll_ross_process][dt]") {
    const std::uint32_t seed = 99;
    const double kappa = 0.5, theta = 0.05, sigma = 0.05, r0 = 0.05;

    auto sample_stdev = [&](double dt) {
        cox_ingersoll_ross_process p(kappa, theta, sigma, r0, price_stream(seed), dt);
        double prev = r0;
        double sum_sq = 0.0;
        const int n = 3000;
        for (int i = 0; i < n; ++i) {
            const double next = p.next();
            const double diff = next - prev;
            sum_sq += diff * diff;
            prev = next;
        }
        return std::sqrt(sum_sq / n);
    };

    const double stdev_annual = sample_stdev(1.0);
    const double stdev_daily = sample_stdev(1.0 / 365.0);
    const double ratio = stdev_daily / stdev_annual;

    CHECK(ratio == Catch::Approx(std::sqrt(1.0 / 365.0)).margin(0.03));
}

TEST_CASE("cox_ingersoll_ross_process rejects non-positive dt",
          "[cox_ingersoll_ross_process][dt]") {
    CHECK_THROWS_AS(cox_ingersoll_ross_process(0.3, 0.03, 0.05, 0.03, price_stream(42), 0.0),
                    std::invalid_argument);
    CHECK_THROWS_AS(cox_ingersoll_ross_process(0.3, 0.03, 0.05, 0.03, price_stream(42), -1.0),
                    std::invalid_argument);
}

TEST_CASE("cox_ingersoll_ross_process struct constructor matches flat constructor",
          "[cox_ingersoll_ross_process][params]") {
    using ores::analytics::quant::service::cox_ingersoll_ross_params;
    using ores::analytics::quant::service::cox_ingersoll_ross_process;

    const cox_ingersoll_ross_params params{
        .kappa = 0.3, .theta = 0.03, .sigma = 0.05, .initial_rate = 0.03};
    const std::uint32_t seed = 42;
    const double dt = 0.25;

    cox_ingersoll_ross_process from_struct(params, price_stream(seed), dt);
    cox_ingersoll_ross_process from_flat(
        params.kappa, params.theta, params.sigma, params.initial_rate, price_stream(seed), dt);

    for (int i = 0; i < 20; ++i) {
        CHECK(from_struct.next() == from_flat.next());
        CHECK(from_struct.current() == from_flat.current());
    }
    CHECK(from_struct.discount_factor(10) == from_flat.discount_factor(10));
}

TEST_CASE("a displaced cox_ingersoll_ross_process stays above minus its shift",
          "[cox_ingersoll_ross_process]") {
    // Feller fails (2 * 0.05 * 0.05 < 0.038^2), so the square root reaches its floor, which the
    // shift puts at -1%.
    cox_ingersoll_ross_process p(0.05, 0.04, 0.038, 0.0, price_stream(99), 1.0 / 252.0, 0.01);
    CHECK(p.current() == 0.0);
    double lowest = 0.0;
    for (int i = 0; i < 252 * 30; ++i)
        lowest = std::min(lowest, p.next());
    CHECK(lowest >= -0.01);
}

TEST_CASE("a displaced cox_ingersoll_ross_process discounts as its shifted rate does",
          "[cox_ingersoll_ross_process]") {
    // The bond of r is the bond of r + shift carried by exp(shift * tau).
    cox_ingersoll_ross_process shifted(0.2, 0.03, 0.05, 0.02, price_stream(5), 1.0, 0.01);
    cox_ingersoll_ross_process plain(0.2, 0.04, 0.05, 0.03, price_stream(5), 1.0, 0.0);
    for (std::size_t years = 1; years <= 30; years += 7)
        CHECK(shifted.discount_factor(years) ==
              Catch::Approx(plain.discount_factor(years) * std::exp(0.01 * years)).epsilon(1e-12));
}

TEST_CASE("a cox_ingersoll_ross_process refuses a negative shift or a start below its floor",
          "[cox_ingersoll_ross_process]") {
    CHECK_THROWS_AS(cox_ingersoll_ross_process(0.2, 0.03, 0.05, 0.02, price_stream(1), 1.0, -0.01),
                    std::invalid_argument);
    CHECK_THROWS_AS(cox_ingersoll_ross_process(0.2, 0.03, 0.05, -0.02, price_stream(1), 1.0, 0.01),
                    std::invalid_argument);
    CHECK_NOTHROW(cox_ingersoll_ross_process(0.2, 0.03, 0.05, -0.005, price_stream(1), 1.0, 0.01));
}

TEST_CASE("the volatility state of a CIR rate scales with the shifted rate",
          "[cox_ingersoll_ross_process]") {
    cox_ingersoll_ross_process p(0.3, 0.03, 0.05, 0.01, price_stream(42), 1.0, 0.01);

    const auto state = p.physical_volatility();
    REQUIRE(state.has_value());
    REQUIRE(state->factor_count == 1);
    CHECK(state->variance() == Catch::Approx(0.05 * 0.05 * 0.02));
    CHECK(state->long_run_variance() == Catch::Approx(0.05 * 0.05 * 0.04));
    CHECK(state->factors[0].reversion == Catch::Approx(0.3));
    // The variance moves only as the rate does, which the backbone states: the factor's own
    // motion would count the square root's skew a second time.
    CHECK(state->factors[0].volatility_of_variance == 0.0);
    CHECK(state->factors[0].correlation == 0.0);
    CHECK(state->backbone == 0.5);
    CHECK(state->level_reversion == Catch::Approx(0.3));
}
