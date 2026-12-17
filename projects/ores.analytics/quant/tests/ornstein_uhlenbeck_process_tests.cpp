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
#include "ores.analytics.quant/service/processes/ornstein_uhlenbeck_process.hpp"
#include "price_stream.hpp"
#include <algorithm>
#include <catch2/catch_approx.hpp>
#include <catch2/catch_test_macros.hpp>
#include <cmath>
#include <numeric>
#include <stdexcept>
#include <vector>

using ores::analytics::quant::service::ornstein_uhlenbeck_process;

TEST_CASE("ornstein_uhlenbeck_process reports the initial price before any next() call",
          "[ornstein_uhlenbeck_process]") {
    ornstein_uhlenbeck_process p(0.1, 100.0, 1.0, 100.0, price_stream(42));
    CHECK(p.current() == 100.0);
}

TEST_CASE("ornstein_uhlenbeck_process next() updates and returns the same value as current()",
          "[ornstein_uhlenbeck_process]") {
    ornstein_uhlenbeck_process p(0.1, 100.0, 1.0, 100.0, price_stream(42));
    const double n = p.next();
    CHECK(n == p.current());
}

TEST_CASE("ornstein_uhlenbeck_process is deterministic for a fixed seed",
          "[ornstein_uhlenbeck_process]") {
    ornstein_uhlenbeck_process a(0.3, 105.0, 2.0, 100.0, price_stream(7));
    ornstein_uhlenbeck_process b(0.3, 105.0, 2.0, 100.0, price_stream(7));

    for (int i = 0; i < 20; ++i)
        CHECK(a.next() == b.next());
}

TEST_CASE("ornstein_uhlenbeck_process with zero volatility decays deterministically toward theta",
          "[ornstein_uhlenbeck_process]") {
    ornstein_uhlenbeck_process p(0.5, 100.0, 0.0, 200.0, price_stream(42));
    double prev = 200.0;
    for (int i = 0; i < 50; ++i) {
        const double next = p.next();
        // Monotonic decay toward theta when starting above it, sigma == 0.
        CHECK(next <= prev);
        CHECK(next >= 100.0);
        prev = next;
    }
    CHECK(prev == Catch::Approx(100.0).margin(1e-6));
}

TEST_CASE("ornstein_uhlenbeck_process mean-reverts toward theta over a long run (statistical)",
          "[ornstein_uhlenbeck_process]") {
    ornstein_uhlenbeck_process p(0.2, 100.0, 1.0, 100.0, price_stream(123));
    std::vector<double> tail;
    for (int i = 0; i < 5000; ++i) {
        const double v = p.next();
        if (i >= 4000)
            tail.push_back(v);
    }
    const double mean = std::accumulate(tail.begin(), tail.end(), 0.0) / tail.size();
    CHECK(mean == Catch::Approx(100.0).margin(1.0));
}

TEST_CASE("ornstein_uhlenbeck_process with kappa <= 0 degenerates to a driftless random walk",
          "[ornstein_uhlenbeck_process]") {
    // kappa == 0 must not divide by zero and must not mean-revert.
    ornstein_uhlenbeck_process p(0.0, 100.0, 0.0, 100.0, price_stream(42));
    // sigma == 0 makes the walk deterministic: price never changes.
    for (int i = 0; i < 10; ++i)
        CHECK(p.next() == Catch::Approx(100.0));
}

TEST_CASE("ornstein_uhlenbeck_process rejects negative sigma", "[ornstein_uhlenbeck_process]") {
    CHECK_THROWS_AS(ornstein_uhlenbeck_process(0.1, 100.0, -1.0, 100.0, price_stream(42)),
                    std::invalid_argument);
}

TEST_CASE("ornstein_uhlenbeck_process rejects a non-positive initial price",
          "[ornstein_uhlenbeck_process]") {
    CHECK_THROWS_AS(ornstein_uhlenbeck_process(0.1, 100.0, 1.0, 0.0, price_stream(42)),
                    std::invalid_argument);
    CHECK_THROWS_AS(ornstein_uhlenbeck_process(0.1, 100.0, 1.0, -5.0, price_stream(42)),
                    std::invalid_argument);
}

// -- dt (year-fraction per tick) coverage --------------------------------

TEST_CASE("ornstein_uhlenbeck_process default dt is exactly today's un-scaled behaviour",
          "[ornstein_uhlenbeck_process][dt]") {
    ornstein_uhlenbeck_process implicit(0.3, 105.0, 2.0, 100.0, price_stream(7));
    ornstein_uhlenbeck_process explicit_default(0.3, 105.0, 2.0, 100.0, price_stream(7), 1.0);

    for (int i = 0; i < 20; ++i)
        CHECK(implicit.next() == explicit_default.next());
}

TEST_CASE("ornstein_uhlenbeck_process per-tick variance scales with dt (statistical)",
          "[ornstein_uhlenbeck_process][dt]") {
    // Same statistical scaling check as hull_white_process's dt coverage --
    // a daily tick's stdev should be ~sqrt(1/365) times an annual tick's,
    // for the same annualised sigma.
    const std::uint32_t seed = 99;
    const double kappa = 0.05, theta = 100.0, sigma = 2.0, x0 = 100.0;

    auto sample_stdev = [&](double dt) {
        ornstein_uhlenbeck_process p(kappa, theta, sigma, x0, price_stream(seed), dt);
        double prev = x0;
        double sum_sq = 0.0;
        const int n = 2000;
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

    CHECK(ratio == Catch::Approx(std::sqrt(1.0 / 365.0)).margin(0.02));
}

TEST_CASE("ornstein_uhlenbeck_process degenerate kappa<=0 branch is dt-aware",
          "[ornstein_uhlenbeck_process][dt]") {
    ornstein_uhlenbeck_process daily(0.0, 100.0, 2.0, 100.0, price_stream(5), 1.0 / 365.0);
    ornstein_uhlenbeck_process annual(0.0, 100.0, 2.0, 100.0, price_stream(5), 1.0);

    double max_abs_diff_daily = 0.0, max_abs_diff_annual = 0.0;
    double prev_daily = 100.0, prev_annual = 100.0;
    for (int i = 0; i < 50; ++i) {
        const double nd = daily.next();
        const double na = annual.next();
        max_abs_diff_daily = std::max(max_abs_diff_daily, std::fabs(nd - prev_daily));
        max_abs_diff_annual = std::max(max_abs_diff_annual, std::fabs(na - prev_annual));
        prev_daily = nd;
        prev_annual = na;
    }
    CHECK(max_abs_diff_daily < max_abs_diff_annual);
}

TEST_CASE("ornstein_uhlenbeck_process rejects non-positive dt",
          "[ornstein_uhlenbeck_process][dt]") {
    CHECK_THROWS_AS(ornstein_uhlenbeck_process(0.1, 100.0, 1.0, 100.0, price_stream(42), 0.0),
                    std::invalid_argument);
    CHECK_THROWS_AS(ornstein_uhlenbeck_process(0.1, 100.0, 1.0, 100.0, price_stream(42), -1.0),
                    std::invalid_argument);
}

TEST_CASE("ornstein_uhlenbeck_process: a step of one tick is the old step",
          "[ornstein_uhlenbeck_process]") {
    ornstein_uhlenbeck_process one_tick(0.3, 100.0, 0.01, 100.0, price_stream(7));
    ornstein_uhlenbeck_process explicit_tick(0.3, 100.0, 0.01, 100.0, price_stream(7));
    for (int i = 0; i < 20; ++i)
        CHECK(one_tick.next() == explicit_tick.next(1.0));
}

TEST_CASE("ornstein_uhlenbeck_process: a long step is the same as many short ones",
          "[ornstein_uhlenbeck_process]") {
    // The transition is exact, so four steps of one tick land where one step of
    // four ticks would, distribution and all: here, on the same seed and the
    // same draw count, the two runs are compared by their spread over seeds.
    constexpr int paths = 400;
    auto spread = [](int steps, double each) {
        std::vector<double> levels;
        levels.reserve(paths);
        for (int seed = 0; seed < paths; ++seed) {
            ornstein_uhlenbeck_process p(0.3, 100.0, 0.01, 100.0, price_stream(seed));
            for (int i = 0; i < steps; ++i)
                p.next(each);
            levels.push_back(p.current());
        }
        const double mean =
            std::accumulate(levels.begin(), levels.end(), 0.0) / static_cast<double>(paths);
        double sum = 0.0;
        for (const double v : levels)
            sum += (v - mean) * (v - mean);
        return sum / static_cast<double>(paths - 1);
    };

    // Each spread is a sample variance over 400 paths, an estimate with a standard
    // error of about 7 per cent, so their ratio moves by about 10 per cent from one
    // draw path to the next. 0.3 is about three of those.
    CHECK(spread(100, 4.0) == Catch::Approx(spread(400, 1.0)).epsilon(0.3));
}

TEST_CASE("ornstein_uhlenbeck_process: a non-positive elapsed is refused",
          "[ornstein_uhlenbeck_process]") {
    ornstein_uhlenbeck_process p(0.3, 100.0, 0.01, 100.0, price_stream(42));
    CHECK_THROWS_AS(p.next(0.0), std::invalid_argument);
    CHECK(p.supports_variable_step());
}
