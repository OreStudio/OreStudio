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
#include "ores.analytics.quant/service/processes/black_karasinski_process.hpp"
#include "ores.analytics.quant/service/processes/cox_ingersoll_ross_process.hpp"
#include "ores.analytics.quant/service/processes/hull_white_process.hpp"
#include "ores.analytics.quant/service/processes/two_factor_gaussian_process.hpp"
#include "ores.analytics.quant/service/processes/unspanned_variance_process.hpp"
#include "ores.analytics.quant/service/processes/vasicek_process.hpp"
#include "price_stream.hpp"
#include <catch2/catch_approx.hpp>
#include <catch2/catch_test_macros.hpp>
#include <cmath>
#include <functional>
#include <memory>
#include <stdexcept>
#include <string>
#include <vector>

namespace {

using namespace ores::analytics::quant;
using service::unspanned_variance_params;
using service::unspanned_variance_process;

constexpr double daily = 1.0 / 252.0;

struct rate_kind {
    std::string name;
    std::function<std::unique_ptr<domain::i_yield_curve_process>(math::rng_stream)> make;
};

std::vector<rate_kind> rate_kinds() {
    return {
        {"hull_white",
         [](math::rng_stream s) {
             return std::make_unique<service::hull_white_process>(
                 0.1, std::vector<double>{0.03}, 0.01, 0.03, s, daily);
         }},
        {"vasicek",
         [](math::rng_stream s) {
             return std::make_unique<service::vasicek_process>(0.1, 0.03, 0.01, 0.03, s, daily);
         }},
        {"cox_ingersoll_ross",
         [](math::rng_stream s) {
             return std::make_unique<service::cox_ingersoll_ross_process>(
                 0.5, 0.03, 0.05, 0.03, s, daily, 0.0);
         }},
        {"black_karasinski",
         [](math::rng_stream s) {
             return std::make_unique<service::black_karasinski_process>(
                 0.3, std::log(0.03), 0.2, 0.03, s, daily);
         }},
        {"two_factor_gaussian",
         [](math::rng_stream s) {
             return std::make_unique<service::two_factor_gaussian_process>(
                 0.5, 0.1, 0.01, 0.006, -0.4, 0.03, s, daily);
         }},
    };
}

math::rng_stream variance_stream(std::uint64_t seed) {
    const auto key = price_stream(seed).key();
    return math::rng_stream(
        {.run_seed = key.run_seed, .series = key.series, .purpose = math::draw_purpose::variance});
}

unspanned_variance_process
wrapped(const rate_kind& kind, std::uint64_t seed, const unspanned_variance_params& params) {
    return unspanned_variance_process(
        kind.make(price_stream(seed)), params, variance_stream(seed), daily);
}

constexpr unspanned_variance_params lively{
    .reversion = 1.0, .volatility_of_variance = 0.6, .correlation = -0.5};

}

TEST_CASE("an unspanned variance leaves every short rate's curve as it was",
          "[unspanned_variance_process]") {
    for (const auto& kind : rate_kinds()) {
        INFO(kind.name);
        auto plain = kind.make(price_stream(11));
        auto with = wrapped(kind, 11, lively);
        for (int i = 0; i < 500; ++i) {
            REQUIRE(with.next() == plain->next());
            if (i % 50 == 0)
                for (const std::size_t ahead : {1u, 21u, 252u})
                    REQUIRE(with.discount_factor(ahead) == plain->discount_factor(ahead));
        }
        CHECK(with.multiplier() != 1.0);
    }
}

TEST_CASE("every short rate states a shock of mean zero and variance one",
          "[unspanned_variance_process]") {
    for (const auto& kind : rate_kinds()) {
        INFO(kind.name);
        auto rate = kind.make(price_stream(3));
        REQUIRE(rate->last_shock() == 0.0);
        constexpr int n = 40000;
        double sum = 0.0;
        double squares = 0.0;
        for (int i = 0; i < n; ++i) {
            rate->next();
            const double z = rate->last_shock().value();
            sum += z;
            squares += z * z;
        }
        const double mean = sum / n;
        CHECK(std::abs(mean) < 0.03);
        CHECK(squares / n - mean * mean == Catch::Approx(1.0).margin(0.04));
    }
}

TEST_CASE("an unspanned variance reverts to the rate's own, moving by its volatility and "
          "with the rate by its correlation",
          "[unspanned_variance_process]") {
    const auto kind = rate_kinds().front();
    auto p = wrapped(kind, 5, lively);
    const double k = lively.reversion;
    const double xi = lively.volatility_of_variance;
    const double decay = std::exp(-k * daily);
    const double mu = -xi * xi / (4.0 * k);
    const double spread = xi * std::sqrt((1.0 - decay * decay) / (2.0 * k));

    constexpr int n = 252 * 400;
    double multiplier = 0.0;
    double sum_z = 0.0;
    double sum_zz = 0.0;
    double sum_zr = 0.0;
    double log_before = std::log(p.multiplier());
    for (int i = 0; i < n; ++i) {
        p.next();
        const double log_after = std::log(p.multiplier());
        const double z = (log_after - mu - (log_before - mu) * decay) / spread;
        const double zr = p.last_shock().value();
        sum_z += z;
        sum_zz += z * z;
        sum_zr += z * zr;
        multiplier += p.multiplier();
        log_before = log_after;
    }
    CHECK(multiplier / n == Catch::Approx(1.0).margin(0.06));
    CHECK(sum_zz / n == Catch::Approx(1.0).margin(0.02));
    CHECK(sum_zr / n == Catch::Approx(lively.correlation).margin(0.02));
    CHECK(std::abs(sum_z / n) < 0.02);
}

TEST_CASE("an unspanned variance is stated as a second factor beside the rate's own",
          "[unspanned_variance_process]") {
    for (const auto& kind : rate_kinds()) {
        INFO(kind.name);
        auto p = wrapped(kind, 9, lively);
        for (int i = 0; i < 300; ++i)
            p.next();
        const auto own = kind.make(price_stream(9));
        for (int i = 0; i < 300; ++i)
            own->next();
        const auto rate = own->physical_volatility().value();
        const auto state = p.physical_volatility().value();

        REQUIRE(state.factor_count == 2);
        CHECK(state.factors[0] == rate.factors[0]);
        CHECK(state.variance() == Catch::Approx(rate.variance() * p.multiplier()));
        CHECK(state.long_run_variance() == rate.long_run_variance());
        CHECK(state.factors[1].long_run_variance == 0.0);
        CHECK(state.factors[1].reversion == lively.reversion);
        CHECK(state.factors[1].volatility_of_variance == lively.volatility_of_variance);
        CHECK(state.factors[1].correlation == lively.correlation);
        CHECK(state.factor_correlation ==
              Catch::Approx(rate.factors[0].correlation * lively.correlation));
        if (rate.factors[0].correlation == 1.0)
            CHECK(state.factor_correlation == lively.correlation);
        CHECK(state.backbone == rate.backbone);
        CHECK(state.level_reversion == rate.level_reversion);
    }
}

TEST_CASE("an unspanned variance with no volatility holds the rate's own variance",
          "[unspanned_variance_process]") {
    const auto kind = rate_kinds().front();
    auto p = wrapped(kind, 2, {.reversion = 1.0, .volatility_of_variance = 0.0});
    for (int i = 0; i < 100; ++i)
        p.next();
    CHECK(p.multiplier() == 1.0);
    CHECK(p.physical_volatility()->factors[1].variance == 0.0);
}

TEST_CASE("an unspanned variance refuses a parameter outside its range",
          "[unspanned_variance_process]") {
    const auto kind = rate_kinds().front();
    const auto refused = [&](const unspanned_variance_params& params) {
        return [&] {
            wrapped(kind, 1, params);
        };
    };
    CHECK_THROWS_AS(refused({.reversion = 0.0, .volatility_of_variance = 0.6})(),
                    std::invalid_argument);
    CHECK_THROWS_AS(refused({.reversion = 1.0, .volatility_of_variance = -0.1})(),
                    std::invalid_argument);
    CHECK_THROWS_AS(
        refused({.reversion = 1.0, .volatility_of_variance = 0.6, .correlation = 1.5})(),
        std::invalid_argument);
    CHECK_THROWS_AS(unspanned_variance_process(nullptr, lively, variance_stream(1), daily),
                    std::invalid_argument);
}
