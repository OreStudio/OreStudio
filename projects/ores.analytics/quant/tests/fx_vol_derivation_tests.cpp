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
#include "ores.analytics.quant/math/fx_vol_derivation.hpp"
#include "ores.analytics.quant/math/return_moments.hpp"
#include "price_stream.hpp"
#include <algorithm>
#include <catch2/catch_approx.hpp>
#include <catch2/catch_test_macros.hpp>
#include <cmath>
#include <cstdint>
#include <optional>
#include <random>
#include <string>
#include <vector>

using namespace ores::analytics::quant::math;

namespace {

double expansion_minimum(const return_shape& shape) {
    double lowest = 1.0;
    for (double z = -12.0; z <= 12.0; z += 1e-3) {
        const double z2 = z * z;
        const double p = 1.0 + shape.skewness * z * (z2 - 3.0) / 6.0 +
                         shape.excess_kurtosis * (z2 * z2 - 6.0 * z2 + 3.0) / 24.0;
        lowest = std::min(lowest, p);
    }
    return lowest;
}

std::vector<double> derivation_normal_returns(double daily_stdev, int n, std::uint64_t seed) {
    auto rng = price_stream(seed);
    std::normal_distribution<double> draw(0.0, daily_stdev);
    std::vector<double> out(static_cast<std::size_t>(n));
    for (auto& r : out)
        r = draw(rng);
    return out;
}

/// Daily returns with a negative skew: mostly small rises, now and then a larger fall.
std::vector<double> derivation_skewed_returns(int n, std::uint64_t seed) {
    auto rng = price_stream(seed);
    std::bernoulli_distribution crash(0.05);
    std::normal_distribution<double> calm(0.0003, 0.005);
    std::normal_distribution<double> fall(-0.006, 0.012);
    std::vector<double> out(static_cast<std::size_t>(n));
    for (auto& r : out)
        r = crash(rng) ? fall(rng) : calm(rng);
    return out;
}

fx_quote_convention derivation_convention() {
    return {.atm = fx_atm_type::delta_neutral,
            .delta = fx_delta_type::spot,
            .favour = fx_risk_reversal_favour::call,
            .butterfly = fx_butterfly_style::broker};
}

}

TEST_CASE("the moments of a small sample are its central moments", "[return_moments]") {
    const std::vector<double> sample{1.0, 2.0, 3.0, 4.0, 10.0};
    const auto m = moments_of(sample);
    REQUIRE(m);
    CHECK(m->count == 5);
    CHECK(m->mean == Catch::Approx(4.0).epsilon(1e-15));
    CHECK(m->stdev == Catch::Approx(std::sqrt(12.5)).epsilon(1e-15));
    CHECK(m->skewness == Catch::Approx(36.0 / std::pow(10.0, 1.5)).epsilon(1e-14));
    CHECK(m->excess_kurtosis == Catch::Approx(278.8 / 100.0 - 3.0).epsilon(1e-14));
}

TEST_CASE("normal returns have no skewness and no excess kurtosis", "[return_moments]") {
    const auto m = moments_of(derivation_normal_returns(0.01, 200'000, 3));
    REQUIRE(m);
    CHECK(m->stdev == Catch::Approx(0.01).epsilon(5e-3));
    CHECK(std::abs(m->skewness) < 3.0 * std::sqrt(6.0 / 200'000.0));
    CHECK(std::abs(m->excess_kurtosis) < 3.0 * std::sqrt(24.0 / 200'000.0));
}

TEST_CASE("a sample of fewer than four returns, or of no spread, has no moments",
          "[return_moments]") {
    CHECK_FALSE(moments_of(std::vector<double>{0.1, 0.2, 0.3}));
    CHECK_FALSE(moments_of(std::vector<double>(50, 0.002)));
}

TEST_CASE("the shape moves from the prior by n over n plus the prior's weight",
          "[return_moments]") {
    const return_moments sample{
        .count = 100, .mean = 0.0, .stdev = 0.01, .skewness = -0.8, .excess_kurtosis = 4.0};
    const auto s =
        shrink(sample, {.shape = {.skewness = 0.0, .excess_kurtosis = 1.0}, .weight = 300.0});
    CHECK(s.skewness == Catch::Approx(0.25 * -0.8).epsilon(1e-15));
    CHECK(s.excess_kurtosis == Catch::Approx(0.25 * 4.0 + 0.75 * 1.0).epsilon(1e-15));
    const auto unshrunk =
        shrink(sample, {.shape = {.skewness = 1.0, .excess_kurtosis = 9.0}, .weight = 0.0});
    CHECK(unshrunk.skewness == -0.8);
    CHECK(unshrunk.excess_kurtosis == 4.0);
}

TEST_CASE("an n-day return's skewness falls as one over root n and its kurtosis as one over n",
          "[return_moments]") {
    const auto s = over_days({.skewness = -0.4, .excess_kurtosis = 3.0}, 25.0);
    CHECK(s.skewness == Catch::Approx(-0.08).epsilon(1e-15));
    CHECK(s.excess_kurtosis == Catch::Approx(0.12).epsilon(1e-15));
}

TEST_CASE("a decay below one keeps the shape of an n-day return for longer", "[return_moments]") {
    const return_shape daily{.skewness = -0.4, .excess_kurtosis = 3.0};
    const auto independent = over_days(daily, 16.0, 1.0);
    CHECK(independent.skewness == over_days(daily, 16.0).skewness);
    CHECK(independent.excess_kurtosis == over_days(daily, 16.0).excess_kurtosis);
    // Sixteen days at a decay of one half: the skewness falls by 16^(1/4) and the excess
    // kurtosis by 16^(1/2).
    const auto clustered = over_days(daily, 16.0, 0.5);
    CHECK(clustered.skewness == Catch::Approx(-0.2).epsilon(1e-14));
    CHECK(clustered.excess_kurtosis == Catch::Approx(0.75).epsilon(1e-14));
    CHECK(std::abs(clustered.skewness) > std::abs(independent.skewness));
    CHECK(clustered.excess_kurtosis > independent.excess_kurtosis);
}

TEST_CASE("the robust band is the median and the median absolute deviation of the sample",
          "[return_moments]") {
    // The median is 3. The distances from it are 2, 1, 0, 1 and 97, whose median is 1.
    const std::vector<double> sample{1.0, 2.0, 3.0, 4.0, 100.0};
    const auto band = robust_limits(sample, 8.0);
    REQUIRE(band);
    CHECK(band->low == Catch::Approx(3.0 - 8.0 * 1.4826).epsilon(1e-15));
    CHECK(band->high == Catch::Approx(3.0 + 8.0 * 1.4826).epsilon(1e-15));

    // An extreme value moves neither the centre nor the scale.
    const std::vector<double> further{1.0, 2.0, 3.0, 4.0, 1e9};
    const auto same = robust_limits(further, 8.0);
    REQUIRE(same);
    CHECK(same->low == band->low);
    CHECK(same->high == band->high);
}

TEST_CASE("the robust band agrees with a sort of the distances on samples of every length",
          "[return_moments]") {
    auto rng = price_stream(21);
    std::student_t_distribution<double> draw(3.0);
    for (std::size_t n = 1; n <= 60; ++n) {
        std::vector<double> sample(n);
        for (auto& x : sample)
            x = draw(rng);
        std::ranges::sort(sample);
        const double median = sample[n / 2];
        std::vector<double> distances;
        for (const double x : sample)
            distances.push_back(std::abs(x - median));
        std::ranges::sort(distances);
        const double scale = 1.4826 * distances[n / 2];
        const auto band = robust_limits(sample, 5.0);
        INFO("a sample of " << n);
        if (scale > 0.0) {
            REQUIRE(band);
            CHECK(band->low == Catch::Approx(median - 5.0 * scale).epsilon(1e-14));
            CHECK(band->high == Catch::Approx(median + 5.0 * scale).epsilon(1e-14));
        } else {
            CHECK_FALSE(band);
        }
    }
}

TEST_CASE("a sample with no scale has no robust band", "[return_moments]") {
    CHECK_FALSE(robust_limits(std::vector<double>{}, 8.0));
    // More than half of the sample is one value, so the median distance is zero.
    CHECK_FALSE(robust_limits(std::vector<double>{5.0, 5.0, 5.0, 7.0}, 8.0));
}

TEST_CASE("the winsorised sums are the sums of the sample held to the band", "[return_moments]") {
    auto rng = price_stream(22);
    std::student_t_distribution<double> draw(2.5);
    std::vector<double> sample(500);
    for (auto& x : sample)
        x = 0.01 * draw(rng);
    const auto raw = power_sums_of(sample);
    auto sorted = sample;
    std::ranges::sort(sorted);
    const auto band = robust_limits(sorted, 4.0);
    REQUIRE(band);
    auto held = sample;
    for (auto& x : held)
        x = std::clamp(x, band->low, band->high);
    REQUIRE(held != sample);
    const auto expected = power_sums_of(held);
    const auto sums = winsorised_power_sums(sorted, raw, *band);
    for (std::size_t power = 0; power < 4; ++power) {
        INFO("power " << power + 1);
        CHECK(sums[power] == Catch::Approx(expected[power]).epsilon(1e-10).margin(1e-18));
    }

    // A band that holds every return moves none of them.
    const clip_limits wide{.low = sorted.front() - 1.0, .high = sorted.back() + 1.0};
    CHECK(winsorised_power_sums(sorted, raw, wide) == raw);
}

TEST_CASE("the Gram-Charlier region holds the normal and the edges Jondeau and Rockinger map",
          "[return_moments]") {
    CHECK(is_gram_charlier_density({.skewness = 0.0, .excess_kurtosis = 0.0}));
    CHECK(is_gram_charlier_density({.skewness = 0.0, .excess_kurtosis = 4.0}));
    CHECK(is_gram_charlier_density({.skewness = 0.5, .excess_kurtosis = 2.0}));
    CHECK_FALSE(is_gram_charlier_density({.skewness = 0.0, .excess_kurtosis = 4.1}));
    CHECK_FALSE(is_gram_charlier_density({.skewness = 0.0, .excess_kurtosis = -0.1}));
    CHECK_FALSE(is_gram_charlier_density({.skewness = 0.1, .excess_kurtosis = 0.0}));
    CHECK_FALSE(is_gram_charlier_density({.skewness = 1.5, .excess_kurtosis = 2.4}));
    // Negative far out, beyond any fixed window: about -0.13 near z = -30.
    CHECK_FALSE(is_gram_charlier_density({.skewness = 0.001, .excess_kurtosis = 0.0001}));
}

TEST_CASE("a shape outside the region is held on its edge with the kurtosis kept",
          "[return_moments]") {
    const return_shape inside{.skewness = -0.3, .excess_kurtosis = 1.5};
    CHECK(hold_in_gram_charlier_region(inside).skewness == inside.skewness);
    CHECK(hold_in_gram_charlier_region(inside).excess_kurtosis == inside.excess_kurtosis);

    for (const return_shape outside : {return_shape{.skewness = -1.6, .excess_kurtosis = 2.0},
                                       return_shape{.skewness = 0.9, .excess_kurtosis = 0.6},
                                       return_shape{.skewness = -0.5, .excess_kurtosis = 7.0}}) {
        const auto held = hold_in_gram_charlier_region(outside);
        INFO("skewness " << outside.skewness << ", kurtosis " << outside.excess_kurtosis);
        CHECK(is_gram_charlier_density(held));
        CHECK(expansion_minimum(held) > -1e-6);
        CHECK(held.excess_kurtosis == std::clamp(outside.excess_kurtosis, 0.0, 4.0));
        CHECK(held.skewness * outside.skewness >= 0.0);
        if (held.skewness != 0.0)
            CHECK_FALSE(is_gram_charlier_density(
                {.skewness = held.skewness * 1.01, .excess_kurtosis = held.excess_kurtosis}));
    }
}

TEST_CASE("the realised volatility is the window's sample stdev, annualised", "[return_moments]") {
    std::vector<double> alternating;
    for (int i = 0; i < 30; ++i)
        alternating.push_back(i % 2 == 0 ? 0.01 : -0.01);
    alternating.insert(alternating.begin(), 0.5);
    const auto v = realised_volatility(alternating, 10, 252.0);
    REQUIRE(v);
    CHECK(*v == Catch::Approx(std::sqrt(10.0 * 1e-4 / 9.0 * 252.0)).epsilon(1e-14));
    CHECK_FALSE(realised_volatility(alternating, 40, 252.0));
    CHECK_FALSE(realised_volatility(alternating, 1, 252.0));
}

TEST_CASE("a derivation reads each expiry's level over its own window and its shape over the "
          "whole history",
          "[fx_vol_derivation]") {
    const auto returns = derivation_skewed_returns(1260, 7);
    const std::vector<fx_expiry> expiries{
        {.label = "1W", .years = 7.0 / 365.0, .convention = derivation_convention()},
        {.label = "3M", .years = 0.25, .convention = derivation_convention()},
        {.label = "1Y", .years = 1.0, .convention = derivation_convention()}};
    const fx_derivation_settings settings{
        .prior = {.shape = {.skewness = 0.0, .excess_kurtosis = 1.0}, .weight = 500.0},
        .level_multiplier = 1.1,
        .shape_clip = std::nullopt};
    const auto d = derive_fx_quotes(returns, expiries, settings);
    REQUIRE(d);
    REQUIRE(d->expiries.size() == 3);
    CHECK(d->moments.skewness < -0.2);
    const auto expected_shape = shrink(d->moments, settings.prior);
    CHECK(d->shape.skewness == expected_shape.skewness);

    const std::vector<int> windows{21, 63, 252};
    for (std::size_t i = 0; i < expiries.size(); ++i) {
        REQUIRE(d->expiries[i]);
        const auto& e = *d->expiries[i];
        INFO(e.label);
        CHECK(e.window == windows[i]);
        CHECK(e.smile.sigma ==
              Catch::Approx(1.1 * *realised_volatility(returns, e.window, 252.0)).epsilon(1e-14));
        const auto shape = hold_in_gram_charlier_region(
            over_days(d->shape, expiries[i].years * 252.0, settings.shape_decay));
        CHECK(e.smile.skewness == shape.skewness);
        CHECK(e.smile.excess_kurtosis == shape.excess_kurtosis);
        CHECK(e.quotes.rr25 < 0.0);
        CHECK(e.quotes.bf25 > 0.0);
    }
    const auto& month = *d->expiries[1];
    const auto& year = *d->expiries[2];
    // A year is four quarters, and a skewness falls as the days to the power of half the decay.
    CHECK(year.smile.skewness / month.smile.skewness ==
          Catch::Approx(std::pow(0.25, 0.5 * settings.shape_decay)).epsilon(1e-12));
    CHECK(std::abs(year.quotes.rr25 / year.quotes.atm) <
          std::abs(month.quotes.rr25 / month.quotes.atm));
}

TEST_CASE("normal returns derive their own volatility and an almost flat smile",
          "[fx_vol_derivation]") {
    const auto returns = derivation_normal_returns(0.006, 1260, 5);
    const std::vector<fx_expiry> year{
        {.label = "1Y", .years = 1.0, .convention = derivation_convention()}};
    const auto d = derive_fx_quotes(
        returns,
        year,
        {.prior = {.shape = {.skewness = 0.0, .excess_kurtosis = 0.0}, .weight = 0.0}});
    REQUIRE(d);
    REQUIRE(d->expiries[0]);
    const auto& q = d->expiries[0]->quotes;
    CHECK(q.atm == Catch::Approx(0.006 * std::sqrt(252.0)).epsilon(0.1));
    CHECK(std::abs(q.rr25) < 0.002 * q.atm);
    CHECK(std::abs(q.bf25) < 0.002 * q.atm);
}

TEST_CASE("an expiry longer than the history is refused alone, naming itself",
          "[fx_vol_derivation]") {
    const auto returns = derivation_normal_returns(0.006, 300, 9);
    const std::vector<fx_expiry> expiries{
        {.label = "1M", .years = 1.0 / 12.0, .convention = derivation_convention()},
        {.label = "2Y", .years = 2.0, .convention = derivation_convention()}};
    const auto d = derive_fx_quotes(returns, expiries, {});
    REQUIRE(d);
    CHECK(d->expiries[0].has_value());
    REQUIRE_FALSE(d->expiries[1].has_value());
    CHECK(d->expiries[1].error().starts_with("2Y: "));
    CHECK_FALSE(derive_fx_quotes(std::vector<double>{0.01, -0.01, 0.02}, expiries, {}));
    const std::vector<fx_expiry> absurd{
        {.label = "1E9Y", .years = 1e9, .convention = derivation_convention()}};
    const auto far_quotes = derive_fx_quotes(returns, absurd, {});
    REQUIRE(far_quotes);
    CHECK_FALSE(far_quotes->expiries[0].has_value());
    CHECK_FALSE(derive_fx_quotes(returns, expiries, {.trading_days_per_year = 0.0}));
}

TEST_CASE("the grid a pass fills is the grid a day at a time fills", "[fx_vol_derivation]") {
    // The pass exists to be the same answer, faster: for every day of the sample and every
    // expiry, it must agree with the day-at-a-time function the feed has always used, to the
    // last digit the floating point allows -- the moment formulas differ in the order they add
    // in, and nothing else does.
    const auto returns = derivation_skewed_returns(600, 11);
    const std::vector<fx_expiry> expiries{
        {.label = "1W", .years = 7.0 / 365.0, .convention = derivation_convention()},
        {.label = "1M", .years = 1.0 / 12.0, .convention = derivation_convention()},
        {.label = "3M", .years = 0.25, .convention = derivation_convention()},
        {.label = "6M", .years = 0.5, .convention = derivation_convention()},
        {.label = "1Y", .years = 1.0, .convention = derivation_convention()},
        {.label = "3Y", .years = 3.0, .convention = derivation_convention()}};

    std::vector<fx_derived_cell> grid(returns.size() * expiries.size());
    REQUIRE(derive_grid(returns, expiries, {}, grid));

    // Four returns are the least a moment can be taken over, so the first three days quote
    // nothing and the day-at-a-time function refuses them outright.
    for (std::size_t day = 0; day < 3; ++day)
        for (std::size_t e = 0; e < expiries.size(); ++e)
            CHECK_FALSE(grid[day * expiries.size() + e].quoted);

    std::size_t quoted = 0;
    for (std::size_t day = 3; day < returns.size(); ++day) {
        const auto one =
            derive_fx_quotes(std::span<const double>(returns.data(), day + 1), expiries, {});
        REQUIRE(one);
        for (std::size_t e = 0; e < expiries.size(); ++e) {
            const auto& cell = grid[day * expiries.size() + e];
            CHECK(cell.quoted == one->expiries[e].has_value());
            if (!cell.quoted)
                continue;
            ++quoted;
            const auto& expected = one->expiries[e]->quotes;
            INFO("day " << day << " expiry " << expiries[e].label);
            CHECK(cell.quotes.atm == Catch::Approx(expected.atm).epsilon(1e-12));
            // The wings are differences of two six-percent volumes, so a part in 10^15 of
            // rounding in a moment shows up in the fifth digit of a butterfly. A nanovol is
            // the tolerance that means "the same answer", and the level is held tighter.
            const auto wing = [](double expected) {
                return Catch::Approx(expected).margin(1e-9);
            };
            CHECK(cell.quotes.rr25 == wing(expected.rr25));
            CHECK(cell.quotes.bf25 == wing(expected.bf25));
            CHECK(cell.quotes.rr10 == wing(expected.rr10));
            CHECK(cell.quotes.bf10 == wing(expected.bf10));
        }
    }
    // Six hundred returns cover the five shorter windows and not the three-year one, so the
    // last day quotes five expiries and refuses the sixth -- the same day the day-at-a-time
    // function agrees with above.
    const auto last = (returns.size() - 1) * expiries.size();
    for (std::size_t e = 0; e < 5; ++e)
        CHECK(grid[last + e].quoted);
    CHECK_FALSE(grid[last + 5].quoted);
    CHECK(quoted > 400 * expiries.size());
}

TEST_CASE("the clip changes an expiry's shape and leaves its level", "[fx_vol_derivation]") {
    auto returns = derivation_normal_returns(0.006, 1260, 13);
    // One day forty times the size of an ordinary one, well before the window of the expiry.
    returns[200] = 0.25;
    const std::vector<fx_expiry> month{
        {.label = "1M", .years = 1.0 / 12.0, .convention = derivation_convention()}};
    const auto raw = derive_fx_quotes(returns, month, {.shape_clip = std::nullopt});
    const auto clipped = derive_fx_quotes(returns, month, {.shape_clip = 8.0});
    REQUIRE(raw);
    REQUIRE(clipped);
    REQUIRE(raw->expiries[0]);
    REQUIRE(clipped->expiries[0]);
    // The one day carries the fourth moment of the returns as they are, and loses it clipped.
    CHECK(raw->moments.excess_kurtosis > 100.0);
    CHECK(clipped->moments.excess_kurtosis == raw->moments.excess_kurtosis);
    CHECK(clipped->shape.excess_kurtosis < 0.1 * raw->shape.excess_kurtosis);
    CHECK(clipped->expiries[0]->smile.sigma == raw->expiries[0]->smile.sigma);
    CHECK(clipped->expiries[0]->quotes.bf25 < raw->expiries[0]->quotes.bf25);

    // A day beyond the band inside the window raises the level, clipped or not: the clip is
    // the shape's, and the level reads the returns as they are.
    returns[1250] = 0.05;
    const auto recent_raw = derive_fx_quotes(returns, month, {.shape_clip = std::nullopt});
    const auto recent_clipped = derive_fx_quotes(returns, month, {.shape_clip = 8.0});
    REQUIRE(recent_raw->expiries[0]);
    REQUIRE(recent_clipped->expiries[0]);
    CHECK(recent_clipped->expiries[0]->smile.sigma == recent_raw->expiries[0]->smile.sigma);
    CHECK(recent_clipped->expiries[0]->smile.sigma > 1.5 * clipped->expiries[0]->smile.sigma);
}

TEST_CASE("the grid and the day at a time agree where the clip moves returns",
          "[fx_vol_derivation]") {
    // Extreme days enter the sample one by one, so the band moves from day to day and the
    // returns outside it change. A band read from a later day than the quote's would show here
    // as a difference on the days before an extreme one.
    auto returns = derivation_skewed_returns(400, 17);
    returns[60] = 0.30;
    returns[150] = -0.22;
    returns[151] = 0.18;
    returns[320] = -0.35;
    const std::vector<fx_expiry> expiries{
        {.label = "1W", .years = 7.0 / 365.0, .convention = derivation_convention()},
        {.label = "3M", .years = 0.25, .convention = derivation_convention()}};
    const fx_derivation_settings settings{.shape_clip = 6.0, .shape_decay = 0.8};

    std::vector<fx_derived_cell> grid(returns.size() * expiries.size());
    REQUIRE(derive_grid(returns, expiries, settings, grid));
    std::size_t quoted = 0;
    for (std::size_t day = 3; day < returns.size(); ++day) {
        const auto one =
            derive_fx_quotes(std::span<const double>(returns.data(), day + 1), expiries, settings);
        REQUIRE(one);
        for (std::size_t e = 0; e < expiries.size(); ++e) {
            const auto& cell = grid[day * expiries.size() + e];
            CHECK(cell.quoted == one->expiries[e].has_value());
            if (!cell.quoted)
                continue;
            ++quoted;
            const auto& expected = one->expiries[e]->quotes;
            INFO("day " << day << " expiry " << expiries[e].label);
            CHECK(cell.quotes.atm == Catch::Approx(expected.atm).epsilon(1e-12));
            CHECK(cell.quotes.rr25 == Catch::Approx(expected.rr25).margin(1e-9));
            CHECK(cell.quotes.bf25 == Catch::Approx(expected.bf25).margin(1e-9));
            CHECK(cell.quotes.rr10 == Catch::Approx(expected.rr10).margin(1e-9));
            CHECK(cell.quotes.bf10 == Catch::Approx(expected.bf10).margin(1e-9));
        }
    }
    CHECK(quoted > 600);
}

TEST_CASE("the grid refuses a cell count that is not one per day and expiry",
          "[fx_vol_derivation]") {
    const auto returns = derivation_normal_returns(0.006, 30, 12);
    const std::vector<fx_expiry> expiries{
        {.label = "1W", .years = 7.0 / 365.0, .convention = derivation_convention()}};
    std::vector<fx_derived_cell> too_small(29);
    CHECK_FALSE(derive_grid(returns, expiries, {}, too_small));
    CHECK_FALSE(derive_grid(returns, expiries, {.trading_days_per_year = 0.0}, too_small));
}
