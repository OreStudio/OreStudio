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
#include "ores.analytics.quant/math/cap_strip.hpp"
#include <algorithm>
#include <catch2/catch_approx.hpp>
#include <catch2/catch_test_macros.hpp>
#include <chrono>
#include <cmath>
#include <numbers>
#include <vector>

using namespace ores::analytics::quant::math;

namespace {

constexpr std::chrono::year_month_day cap_spot_date{
    std::chrono::year{2026}, std::chrono::December, std::chrono::day{10}};

/// A curve whose continuously compounded rate is @p rate at every date, one point a quarter.
std::vector<fx_curve_point> flat_cap_curve(double rate, int years) {
    std::vector<fx_curve_point> curve;
    for (int quarter = 1; quarter <= 4 * years; ++quarter) {
        const int days = static_cast<int>(std::lround(quarter * 365.25 / 4.0));
        curve.push_back({.date = std::chrono::year_month_day(std::chrono::sys_days(cap_spot_date) +
                                                             std::chrono::days(days)),
                         .discount_factor = std::exp(-rate * days / 365.0)});
    }
    return curve;
}

std::vector<caplet_period>
strip_of(double maturity, double index, double rate = 0.04, caplet_rate kind = caplet_rate::term) {
    std::vector<caplet_period> strip(caplet_count(maturity, index, kind));
    REQUIRE(fill_cap_strip(flat_cap_curve(rate, 30), cap_spot_date, maturity, index, kind, strip)
                .has_value());
    return strip;
}

/// Each caplet's normal total variance at one Bachelier volatility.
std::vector<double> at_volatility(const std::vector<caplet_period>& strip, double volatility) {
    std::vector<double> out;
    for (const auto& c : strip)
        out.push_back(volatility * volatility * c.fixing_years);
    return out;
}

double bachelier_put(double forward, double strike, double total_variance) {
    return bachelier_call(forward, strike, total_variance) - (forward - strike);
}

}

TEST_CASE("a term rate's cap holds every period of its index but the first", "[cap_strip]") {
    CHECK(caplet_count(1.0, 0.25, caplet_rate::term) == 3);
    CHECK(caplet_count(5.0, 0.5, caplet_rate::term) == 9);
    CHECK(caplet_count(0.25, 0.25, caplet_rate::term) == 0);
}

TEST_CASE("a compounded overnight cap holds every period, the first included", "[cap_strip]") {
    CHECK(caplet_count(1.0, 0.25, caplet_rate::compounded_overnight) == 4);
    CHECK(caplet_count(0.25, 0.25, caplet_rate::compounded_overnight) == 1);
}

TEST_CASE("a compounded overnight caplet's variance runs to a third of the way through its period",
          "[cap_strip]") {
    const auto strip = strip_of(1.0, 0.25, 0.04, caplet_rate::compounded_overnight);
    REQUIRE(strip.size() == 4);
    for (std::size_t i = 0; i < strip.size(); ++i)
        CHECK(strip[i].fixing_years == Catch::Approx(0.25 * static_cast<double>(i) + 0.25 / 3.0));
    const auto term = strip_of(1.0, 0.25);
    CHECK(strip[1].forward == Catch::Approx(term[0].forward).epsilon(1e-12));
    CHECK(strip[1].weight == Catch::Approx(term[0].weight).epsilon(1e-12));
}

TEST_CASE("a caplet's forward is the simple rate between its discount factors", "[cap_strip]") {
    const auto strip = strip_of(2.0, 0.5);
    REQUIRE(strip.size() == 3);
    for (std::size_t i = 0; i < strip.size(); ++i) {
        CHECK(strip[i].fixing_years == Catch::Approx(0.5 * static_cast<double>(i + 1)));
        const double accrual =
            strip[i].weight / std::exp(-0.04 * (strip[i].fixing_years + 0.5) * 365.25 / 365.0);
        CHECK(strip[i].forward ==
              Catch::Approx((std::exp(0.04 * accrual) - 1.0) / accrual).epsilon(1e-3));
    }
}

TEST_CASE("a Bachelier call at no variance is its intrinsic value, and at the money its "
          "deviation over root two pi",
          "[cap_strip]") {
    CHECK(bachelier_call(0.04, 0.03, 0.0) == Catch::Approx(0.01));
    CHECK(bachelier_call(0.03, 0.04, 0.0) == 0.0);
    CHECK(bachelier_call(0.04, 0.04, 1e-4) ==
          Catch::Approx(0.01 / std::sqrt(2.0 * std::numbers::pi)));
}

TEST_CASE("a cap's time value is its floor's", "[cap_strip]") {
    const auto strip = strip_of(5.0, 0.25);
    const auto variances = at_volatility(strip, 0.009);
    for (const double strike : {0.02, 0.04, 0.06}) {
        double floor = 0.0;
        for (std::size_t i = 0; i < strip.size(); ++i)
            floor += strip[i].weight * (bachelier_put(strip[i].forward, strike, variances[i]) -
                                        std::max(strike - strip[i].forward, 0.0));
        CHECK(cap_time_value(strip, variances, strike) == Catch::Approx(floor).epsilon(1e-12));
    }
}

TEST_CASE("at the ATM strike a cap and a floor are worth the same", "[cap_strip]") {
    const auto strip = strip_of(10.0, 0.5);
    const auto variances = at_volatility(strip, 0.01);
    const double atm = cap_atm_strike(strip);
    double cap = 0.0;
    double floor = 0.0;
    for (std::size_t i = 0; i < strip.size(); ++i) {
        cap += strip[i].weight * bachelier_call(strip[i].forward, atm, variances[i]);
        floor += strip[i].weight * bachelier_put(strip[i].forward, atm, variances[i]);
    }
    CHECK(cap == Catch::Approx(floor).epsilon(1e-12));
}

TEST_CASE("caplets at one volatility give that volatility flat", "[cap_strip]") {
    const auto strip = strip_of(5.0, 0.25);
    const auto variances = at_volatility(strip, 0.0085);
    for (const double strike : {cap_atm_strike(strip), 0.02, 0.07}) {
        const auto flat = cap_flat_normal_volatility(strip, variances, strike);
        REQUIRE(flat.has_value());
        CHECK(*flat == Catch::Approx(0.0085).epsilon(1e-9));
    }
}

TEST_CASE("a cap at its flat volatility is worth its caplets at their own", "[cap_strip]") {
    const auto strip = strip_of(10.0, 0.25);
    std::vector<double> variances;
    double lowest = 1.0;
    double highest = 0.0;
    for (const auto& c : strip) {
        const double volatility = 0.006 + 0.0004 * c.fixing_years;
        lowest = std::min(lowest, volatility);
        highest = std::max(highest, volatility);
        variances.push_back(volatility * volatility * c.fixing_years);
    }
    for (const double strike : {cap_atm_strike(strip), 0.025, 0.06}) {
        const auto flat = cap_flat_normal_volatility(strip, variances, strike);
        REQUIRE(flat.has_value());
        CHECK(cap_time_value(strip, at_volatility(strip, *flat), strike) ==
              Catch::Approx(cap_time_value(strip, variances, strike)).epsilon(1e-10));
        CHECK(*flat > lowest);
        CHECK(*flat < highest);
    }
}

TEST_CASE("a cap with no time value has no flat volatility", "[cap_strip]") {
    const auto strip = strip_of(2.0, 0.25);
    const std::vector<double> none(strip.size(), 0.0);
    CHECK_FALSE(cap_flat_normal_volatility(strip, none, 0.04).has_value());
}

TEST_CASE("a cap too far from the money to strip is not quoted, and a nearer one is",
          "[cap_strip]") {
    const auto strip = strip_of(2.0, 0.25, 0.045);
    const auto variances = at_volatility(strip, 0.0045);
    CHECK_FALSE(cap_flat_normal_volatility(strip, variances, 0.01).has_value());
    const auto nearer = cap_flat_normal_volatility(strip, variances, 0.035);
    REQUIRE(nearer.has_value());
    CHECK(*nearer == Catch::Approx(0.0045).epsilon(1e-9));
}

TEST_CASE("a strip of the wrong length, or a cap of no caplet, is refused", "[cap_strip]") {
    const auto curve = flat_cap_curve(0.04, 5);
    std::vector<caplet_period> wrong(2);
    CHECK_FALSE(
        fill_cap_strip(curve, cap_spot_date, 1.0, 0.25, caplet_rate::term, wrong).has_value());
    std::vector<caplet_period> none;
    CHECK_FALSE(
        fill_cap_strip(curve, cap_spot_date, 0.25, 0.25, caplet_rate::term, none).has_value());
    const auto strip = strip_of(1.0, 0.25);
    const std::vector<double> short_variances(strip.size() - 1, 1e-4);
    CHECK_FALSE(cap_flat_normal_volatility(strip, short_variances, 0.04).has_value());
}
