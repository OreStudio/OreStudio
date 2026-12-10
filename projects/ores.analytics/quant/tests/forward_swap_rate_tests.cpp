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
#include "ores.analytics.quant/math/forward_swap_rate.hpp"
#include <catch2/catch_approx.hpp>
#include <catch2/catch_test_macros.hpp>
#include <chrono>
#include <cmath>
#include <vector>

using namespace ores::analytics::quant::math;

namespace {

constexpr std::chrono::year_month_day spot_date{
    std::chrono::year{2026}, std::chrono::December, std::chrono::day{10}};

/// A curve whose continuously compounded rate is @p rate at every date, one point a quarter.
std::vector<fx_curve_point> flat_curve(double rate, int years) {
    std::vector<fx_curve_point> curve;
    for (int quarter = 1; quarter <= 4 * years; ++quarter) {
        const int days = static_cast<int>(std::lround(quarter * 365.25 / 4.0));
        curve.push_back({.date = std::chrono::year_month_day(std::chrono::sys_days(spot_date) +
                                                             std::chrono::days(days)),
                         .discount_factor = std::exp(-rate * days / 365.0)});
    }
    return curve;
}

}

TEST_CASE("a flat curve's forward swap rate is its rate compounded once a year",
          "[forward_swap_rate]") {
    // On a flat curve each year's payment is worth its discount times e^(r d) - 1, over an
    // accrual d near one, so the par rate is that annual rate whatever the start and the term.
    constexpr double rate = 0.04;
    const auto curve = flat_curve(rate, 30);
    for (const double expiry : {0.0, 0.25, 1.0, 5.0})
        for (const double term : {1.0, 2.0, 10.0}) {
            const auto swap = forward_swap_rate(curve, spot_date, expiry, term);
            REQUIRE(swap);
            CHECK(*swap == Catch::Approx(std::exp(rate) - 1.0).epsilon(1e-4));
        }
}

TEST_CASE("a rising curve's forward swap rate rises with the swap's start", "[forward_swap_rate]") {
    std::vector<fx_curve_point> curve = flat_curve(0.0, 30);
    for (std::size_t i = 0; i < curve.size(); ++i) {
        const double years = static_cast<double>(i + 1) / 4.0;
        curve[i].discount_factor = std::exp(-(0.02 + 0.001 * years) * years);
    }
    const auto near = forward_swap_rate(curve, spot_date, 1.0, 5.0);
    const auto far = forward_swap_rate(curve, spot_date, 10.0, 5.0);
    REQUIRE(near);
    REQUIRE(far);
    CHECK(*far > *near);
}

TEST_CASE("a swap of a broken term pays a short last period", "[forward_swap_rate]") {
    // On a flat curve every period's rate is the same, so a stub changes the par rate only by
    // its own compounding: the annual rate of a 2.5 year swap is that of a 2 or a 3 year one.
    constexpr double rate = 0.04;
    const auto curve = flat_curve(rate, 30);
    const auto broken = forward_swap_rate(curve, spot_date, 1.0, 2.5);
    REQUIRE(broken);
    CHECK(*broken == Catch::Approx(std::exp(rate) - 1.0).epsilon(1e-2));
    // A half-year stub accrues at the half-year rate, (e^(r/2) - 1) / (1/2), below the annual.
    CHECK(*broken < *forward_swap_rate(curve, spot_date, 1.0, 2.0));
}

TEST_CASE("a swap that outlasts a flat curve is priced as if the curve went on",
          "[forward_swap_rate]") {
    // Holding a flat curve flat past its end is the same curve, so a swap that ends after ten
    // years of curve is priced as on thirty.
    const auto short_curve = flat_curve(0.03, 10);
    const auto long_curve = flat_curve(0.03, 30);
    for (const auto& [expiry, term] : {std::pair{5.0, 10.0}, {10.0, 30.0}, {12.0, 3.0}}) {
        const auto outlasting = forward_swap_rate(short_curve, spot_date, expiry, term);
        const auto covered = forward_swap_rate(long_curve, spot_date, expiry, term);
        REQUIRE(outlasting);
        REQUIRE(covered);
        CHECK(*outlasting == Catch::Approx(*covered).epsilon(1e-6));
    }
}

TEST_CASE("past a rising curve's end its last zero rate holds, not its slope",
          "[forward_swap_rate]") {
    // The zero rate rises from 1% by 0.2% a year to 3% at ten years, where the curve ends. Held
    // flat, a swap wholly past the end pays that 3% compounded once a year; carrying the slope on
    // would give the last forward rate, near 5%.
    std::vector<fx_curve_point> curve = flat_curve(0.0, 10);
    for (std::size_t i = 0; i < curve.size(); ++i) {
        const double years = static_cast<double>(i + 1) / 4.0;
        curve[i].discount_factor = std::exp(-(0.01 + 0.002 * years) * years);
    }
    const auto swap = forward_swap_rate(curve, spot_date, 12.0, 3.0);
    REQUIRE(swap);
    CHECK(*swap == Catch::Approx(std::exp(0.03) - 1.0).epsilon(1e-3));
}

TEST_CASE("a swap that starts on the curve's last point reads it, then holds it",
          "[forward_swap_rate]") {
    const auto curve = flat_curve(0.03, 10);
    const auto years =
        static_cast<double>(
            (std::chrono::sys_days(curve.back().date) - std::chrono::sys_days(spot_date)).count()) /
        365.25;
    const auto swap = forward_swap_rate(curve, spot_date, years, 2.0);
    REQUIRE(swap);
    CHECK(*swap == Catch::Approx(std::exp(0.03) - 1.0).epsilon(1e-4));
}

TEST_CASE("a swap the curve cannot price is refused", "[forward_swap_rate]") {
    const std::vector<fx_curve_point> spot_only{{.date = spot_date, .discount_factor = 1.0}};
    const auto held = forward_swap_rate(spot_only, spot_date, 1.0, 1.0);
    REQUIRE_FALSE(held);
    CHECK(held.error().ends_with("so it states no rate to hold past its end"));
    const auto curve = flat_curve(0.03, 10);
    CHECK_FALSE(forward_swap_rate(curve, spot_date, -1.0, 1.0));
    CHECK_FALSE(forward_swap_rate(curve, spot_date, 1.0, 0.0));
    CHECK_FALSE(forward_swap_rate({}, spot_date, 1.0, 1.0));
}
