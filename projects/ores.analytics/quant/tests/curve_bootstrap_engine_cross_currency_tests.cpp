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
#include "ores.analytics.quant/service/curve_bootstrap_engine.hpp"
#include "ores.analytics.quant/service/day_count_calculator.hpp"
#include "test_helpers.hpp"
#include <catch2/catch_approx.hpp>
#include <catch2/catch_test_macros.hpp>
#include <chrono>
#include <cmath>
#include <stdexcept>
#include <vector>

using ores::analytics::quant::service::bootstrap_curve_role_code;
using ores::analytics::quant::service::bootstrap_pillar;
using ores::analytics::quant::service::bootstrapped_point;
using ores::analytics::quant::service::cross_currency_curves;
using ores::analytics::quant::service::curve_bootstrap_engine;
using ores::analytics::quant::service::discount_curve_required_error;
using ores::analytics::quant::service::interpolation_method_code;
using namespace std::chrono;

namespace {

constexpr auto xccy_method = interpolation_method_code::LOG_LINEAR_DISCOUNT;
const auto xccy_value_date = 2026y / January / 2d;
const auto xccy_six_months = 2026y / July / 2d;
const auto xccy_one_year = 2027y / January / 4d;

std::vector<bootstrapped_point> xccy_flat_curve(double rate) {
    const auto at = [&](year_month_day d) {
        const auto days = (sys_days(d) - sys_days(xccy_value_date)).count();
        return bootstrapped_point{"", d, std::exp(-rate * static_cast<double>(days) / 365.0)};
    };
    return {at(xccy_value_date), at(xccy_six_months), at(xccy_one_year)};
}

}

TEST_CASE("an FX_FORWARD pillar places the curve by covered interest parity",
          "[curve_bootstrap_engine]") {
    const auto foreign = xccy_flat_curve(0.03);
    cross_currency_curves cross;
    cross.foreign_discount = &foreign;
    cross.fx_spot = 1.25;

    const std::vector<bootstrap_pillar> pillars{
        {"6M", bootstrap_curve_role_code::FX_FORWARD, 150.0, xccy_value_date, xccy_six_months, {}}};
    const auto points = curve_bootstrap_engine::bootstrap(
        xccy_value_date, pillars, A365, xccy_method, nullptr, &cross);

    REQUIRE(points.size() == 1);
    CHECK(points[0].discount_factor == Catch::Approx(0.9735507897698464).epsilon(1e-12));

    cross.domestic_is_base = true;
    const auto inverted = curve_bootstrap_engine::bootstrap(
        xccy_value_date, pillars, A365, xccy_method, nullptr, &cross);
    REQUIRE(inverted.size() == 1);
    CHECK(inverted[0].discount_factor == Catch::Approx(0.9970562000380495).epsilon(1e-12));
}

TEST_CASE("an XCCY_BASIS pillar values the currency's leg with both notional exchanges at zero",
          "[curve_bootstrap_engine]") {
    const auto foreign = xccy_flat_curve(0.03);
    const auto projection = xccy_flat_curve(0.035);
    cross_currency_curves cross;
    cross.foreign_discount = &foreign;
    cross.domestic_projection = &projection;

    const std::vector<bootstrap_pillar> pillars{{"6M",
                                                 bootstrap_curve_role_code::XCCY_BASIS,
                                                 -0.002,
                                                 xccy_value_date,
                                                 xccy_six_months,
                                                 {xccy_six_months}},
                                                {"1Y",
                                                 bootstrap_curve_role_code::XCCY_BASIS,
                                                 -0.002,
                                                 xccy_value_date,
                                                 xccy_one_year,
                                                 {xccy_six_months, xccy_one_year}}};
    const auto points = curve_bootstrap_engine::bootstrap(
        xccy_value_date, pillars, A365, xccy_method, nullptr, &cross);

    REQUIRE(points.size() == 2);
    CHECK(points[0].discount_factor == Catch::Approx(0.9837524653219696).epsilon(1e-12));
    CHECK(points[1].discount_factor == Catch::Approx(0.9673306321696444).epsilon(1e-12));
}

TEST_CASE("a cross-currency pillar without the curves it reads is refused",
          "[curve_bootstrap_engine]") {
    const std::vector<bootstrap_pillar> forward{
        {"6M", bootstrap_curve_role_code::FX_FORWARD, 150.0, xccy_value_date, xccy_six_months, {}}};
    CHECK_THROWS_AS(curve_bootstrap_engine::bootstrap(xccy_value_date, forward, A365, xccy_method),
                    discount_curve_required_error);

    const auto short_curve = std::vector<bootstrapped_point>{{"", xccy_value_date, 1.0}};
    cross_currency_curves cross;
    cross.foreign_discount = &short_curve;
    cross.fx_spot = 1.25;
    CHECK_THROWS_AS(curve_bootstrap_engine::bootstrap(
                        xccy_value_date, forward, A365, xccy_method, nullptr, &cross),
                    discount_curve_required_error);

    const auto foreign = xccy_flat_curve(0.03);
    cross.foreign_discount = &foreign;
    cross.fx_spot = 0.0;
    CHECK_THROWS_AS(curve_bootstrap_engine::bootstrap(
                        xccy_value_date, forward, A365, xccy_method, nullptr, &cross),
                    std::invalid_argument);

    const std::vector<bootstrap_pillar> basis{{"6M",
                                               bootstrap_curve_role_code::XCCY_BASIS,
                                               -0.002,
                                               xccy_value_date,
                                               xccy_six_months,
                                               {xccy_six_months}}};
    cross.fx_spot = 1.25;
    CHECK_THROWS_AS(curve_bootstrap_engine::bootstrap(
                        xccy_value_date, basis, A365, xccy_method, nullptr, &cross),
                    discount_curve_required_error);
}

TEST_CASE("an XCCY_BASIS pillar whose schedule does not end at its maturity is refused",
          "[curve_bootstrap_engine]") {
    const auto projection = xccy_flat_curve(0.035);
    cross_currency_curves cross;
    cross.domestic_projection = &projection;

    const std::vector<bootstrap_pillar> pillars{{"1Y",
                                                 bootstrap_curve_role_code::XCCY_BASIS,
                                                 -0.002,
                                                 xccy_value_date,
                                                 xccy_one_year,
                                                 {xccy_six_months}}};
    CHECK_THROWS_AS(curve_bootstrap_engine::bootstrap(
                        xccy_value_date, pillars, A365, xccy_method, nullptr, &cross),
                    std::invalid_argument);
}
