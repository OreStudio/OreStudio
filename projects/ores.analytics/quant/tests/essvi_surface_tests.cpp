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
#include <array>
#include <catch2/catch_approx.hpp>
#include <catch2/catch_test_macros.hpp>
#include <cmath>
#include <initializer_list>
#include <optional>
#include <random>
#include <tuple>
#include <vector>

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

namespace {

std::vector<essvi_quote>
quotes_of(const essvi_slice& slice, double years, std::initializer_list<double> monies) {
    std::vector<essvi_quote> out;
    for (const double k : monies)
        out.push_back(
            {.money = k, .volatility = std::sqrt(essvi_total_variance(slice, k) / years)});
    return out;
}

}

TEST_CASE("a slice is fitted back from its own quotes", "[essvi_surface]") {
    // A Black smile in log-moneyness, as an FX pair quotes, and a normal smile in K - F, as a
    // swaption pillar quotes: the slice reads both alike.
    const essvi_slice fx{.theta = 0.01 * 0.5, .rho = -0.3, .psi = 0.05};
    const essvi_slice rate{.theta = 0.0108 * 0.0108 * 2.0, .rho = 0.4, .psi = 0.004};
    for (const auto& [slice, years, step] :
         {std::tuple{fx, 0.5, 0.05}, std::tuple{rate, 2.0, 0.0153}}) {
        const auto quotes = quotes_of(slice, years, {-2.0 * step, -step, 0.0, step, 2.0 * step});
        const auto fit = fit_essvi_slice(quotes, years);
        REQUIRE(fit);
        CHECK(fit->converged);
        CHECK(fit->slice.theta == Catch::Approx(slice.theta).epsilon(1e-6));
        CHECK(fit->slice.rho == Catch::Approx(slice.rho).epsilon(1e-4));
        CHECK(fit->slice.psi == Catch::Approx(slice.psi).epsilon(1e-4));
        CHECK(fit->max_error < 1e-9);
    }
}

TEST_CASE("a noisy smile is fitted within its noise, and a quote's weight pulls the fit",
          "[essvi_surface]") {
    const essvi_slice clean{.theta = 0.01 * 0.01 * 2.0, .rho = 0.3, .psi = 0.003};
    auto quotes = quotes_of(clean, 2.0, {-0.028, -0.014, 0.0, 0.014, 0.028});
    const std::array<double, 5> noise{0.0002, -0.0001, 0.00015, -0.0002, 0.0001};
    for (std::size_t i = 0; i < quotes.size(); ++i)
        quotes[i].volatility += noise[i];
    const auto fit = fit_essvi_slice(quotes, 2.0);
    REQUIRE(fit);
    // The fit leaves the quotes about as far as the noise put them, and stays nearer the clean
    // smile than the largest noise, since three parameters cannot follow five shocks.
    CHECK(fit->max_error < 0.0003);
    for (const double k : {-0.028, -0.014, 0.0, 0.014, 0.028})
        CHECK(std::abs(std::sqrt(essvi_total_variance(fit->slice, k) / 2.0) -
                       std::sqrt(essvi_total_variance(clean, k) / 2.0)) < 0.0002);

    auto heavy = quotes;
    heavy[2].weight = 1000.0;
    const auto pulled = fit_essvi_slice(heavy, 2.0);
    REQUIRE(pulled);
    const auto at_money = [](const essvi_slice_fit& f) {
        return std::sqrt(essvi_total_variance(f.slice, 0.0) / 2.0);
    };
    CHECK(std::abs(at_money(*pulled) - heavy[2].volatility) <
          std::abs(at_money(*fit) - quotes[2].volatility) + 1e-12);
}

TEST_CASE("a slice that cannot be fitted is refused, naming why", "[essvi_surface]") {
    const std::vector<essvi_quote> two{{.money = 0.0, .volatility = 0.01},
                                       {.money = 0.01, .volatility = 0.011}};
    CHECK(fit_essvi_slice(two, 1.0).error() ==
          "A slice with 0 pinned parameter(s) needs quotes at 3 distinct monies, and 2 are given.");
    const std::vector<essvi_quote> repeated{{.money = 0.0, .volatility = 0.01},
                                            {.money = 0.0, .volatility = 0.011},
                                            {.money = 0.01, .volatility = 0.012}};
    CHECK_FALSE(fit_essvi_slice(repeated, 1.0));
    const std::vector<essvi_quote> negative{{.money = -0.01, .volatility = 0.01},
                                            {.money = 0.0, .volatility = -0.01},
                                            {.money = 0.01, .volatility = 0.012}};
    CHECK(fit_essvi_slice(negative, 1.0).error() ==
          "The quote at money 0 states a volatility of -0.01, which is not positive and finite.");
    const std::vector<essvi_quote> three{{.money = -0.01, .volatility = 0.01},
                                         {.money = 0.0, .volatility = 0.01},
                                         {.money = 0.01, .volatility = 0.012}};
    CHECK(fit_essvi_slice(three, 0.0).error() == "An expiry of 0 years cannot be fitted.");
    CHECK(fit_essvi_slice(three, 1.0).has_value());
}

TEST_CASE("a slice between two expiries keeps the surface calendar-free, and one outside them "
          "keeps the nearest slice's volatility",
          "[essvi_surface]") {
    const std::vector<essvi_expiry> expiries{
        {.expiry_id = "1Y", .years = 1.0, .slice = {.theta = 0.02, .rho = -0.3, .psi = 0.1}},
        {.expiry_id = "2Y", .years = 2.0, .slice = {.theta = 0.05, .rho = -0.1, .psi = 0.2}}};
    REQUIRE(essvi_calendar_free(expiries[0].slice, expiries[1].slice));
    const auto at_one = essvi_slice_at(expiries, 1.0);
    CHECK(at_one.theta == expiries[0].slice.theta);
    const auto between = essvi_slice_at(expiries, 1.5);
    CHECK(between.theta == Catch::Approx(0.035));
    CHECK(between.psi == Catch::Approx(0.15));
    CHECK(between.rho * between.psi == Catch::Approx(0.5 * (-0.03 - 0.02)));
    CHECK(essvi_calendar_free(expiries[0].slice, between));
    CHECK(essvi_calendar_free(between, expiries[1].slice));
    const auto before = essvi_slice_at(expiries, 0.25);
    CHECK(before.theta / 0.25 == Catch::Approx(expiries[0].slice.theta / 1.0));
    CHECK(before.psi / std::sqrt(before.theta) ==
          Catch::Approx(expiries[0].slice.psi / std::sqrt(expiries[0].slice.theta)));
    const auto after = essvi_slice_at(expiries, 5.0);
    CHECK(after.theta / 5.0 == Catch::Approx(expiries[1].slice.theta / 2.0));
    CHECK(after.rho == expiries[1].slice.rho);
}

TEST_CASE("a pinned parameter keeps its value, and the rest are fitted around it",
          "[essvi_surface]") {
    const essvi_slice slice{.theta = 0.01 * 0.01 * 2.0, .rho = -0.4, .psi = 0.003};
    const auto quotes = quotes_of(slice, 2.0, {-0.028, -0.014, 0.0, 0.014, 0.028});

    // The quotes' own rho, pinned, fits them back exactly.
    const auto exact = fit_essvi_slice(quotes, 2.0, {.rho = -0.4});
    REQUIRE(exact);
    CHECK(exact->slice.rho == -0.4);
    CHECK(exact->slice.theta == Catch::Approx(slice.theta).epsilon(1e-6));
    CHECK(exact->slice.psi == Catch::Approx(slice.psi).epsilon(1e-4));

    // Another rho, pinned, stays where it is, and the fit misses the quotes by what it costs.
    const auto pinned = fit_essvi_slice(quotes, 2.0, {.rho = 0.2});
    REQUIRE(pinned);
    CHECK(pinned->slice.rho == 0.2);
    CHECK(pinned->max_error > 1e-5);

    const auto curved = fit_essvi_slice(quotes, 2.0, {.psi = 0.004});
    REQUIRE(curved);
    CHECK(curved->slice.psi == 0.004);
}

TEST_CASE("a pinned slice needs fewer quotes, and a pin out of bounds is refused",
          "[essvi_surface]") {
    const essvi_slice slice{.theta = 0.01 * 0.01 * 2.0, .rho = -0.4, .psi = 0.003};
    const auto two = quotes_of(slice, 2.0, {0.0, -0.014});

    CHECK_FALSE(fit_essvi_slice(two, 2.0));
    const auto pinned = fit_essvi_slice(two, 2.0, {.rho = -0.4});
    REQUIRE(pinned);
    CHECK(pinned->slice.psi == Catch::Approx(slice.psi).epsilon(1e-3));

    CHECK_FALSE(fit_essvi_slice(two, 2.0, {.rho = 1.5}));
    CHECK_FALSE(fit_essvi_slice(two, 2.0, {.psi = -0.1}));
}
