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
#include <algorithm>
#include <cmath>
#include <format>

namespace ores::analytics::quant::math {

namespace {

constexpr double days_per_year = 365.25;
constexpr double accrual_basis = 365.0;

}

std::chrono::sys_days date_after_spot(std::chrono::year_month_day spot_date, double years) {
    return std::chrono::sys_days{spot_date} +
           std::chrono::days(static_cast<int>(std::lround(years * days_per_year)));
}

std::expected<double, std::string> held_discount_factor(std::span<const fx_curve_point> curve,
                                                        std::chrono::year_month_day spot_date,
                                                        std::chrono::sys_days at,
                                                        const std::string& context) {
    const std::chrono::sys_days spot{spot_date};
    if (curve.empty() || at <= std::chrono::sys_days{curve.back().date})
        return discount_factor_at(curve, spot_date, std::chrono::year_month_day{at}, context);
    const std::chrono::sys_days last{curve.back().date};
    const auto factor = discount_factor_at(curve, spot_date, curve.back().date, context);
    if (!factor)
        return factor;
    const auto held_days = static_cast<double>((last - spot).count());
    if (!(held_days > 0.0))
        return std::unexpected(context +
                               ": the curve's last point is the spot date, so it states no "
                               "rate to hold past its end");
    return std::pow(*factor, static_cast<double>((at - spot).count()) / held_days);
}

std::expected<double, std::string> forward_swap_rate(std::span<const fx_curve_point> curve,
                                                     std::chrono::year_month_day spot_date,
                                                     double expiry_years,
                                                     double term_years) {
    if (!(expiry_years >= 0.0) || !std::isfinite(expiry_years))
        return std::unexpected(
            std::format("A swap's start of {} years is not a finite time from now.", expiry_years));
    if (!(term_years > 0.0) || !std::isfinite(term_years))
        return std::unexpected(
            std::format("A swap's term of {} years is not positive and finite.", term_years));
    const auto context = std::format("the {}Y into {}Y swap", expiry_years, term_years);
    const auto discount = [&](std::chrono::sys_days at) {
        return held_discount_factor(curve, spot_date, at, context);
    };
    const auto start = date_after_spot(spot_date, expiry_years);
    const auto first = discount(start);
    if (!first)
        return std::unexpected(first.error());
    const auto payments = static_cast<int>(std::ceil(term_years - 1e-9));
    double annuity = 0.0;
    double last = *first;
    auto previous = start;
    for (int i = 1; i <= payments; ++i) {
        const auto paid =
            date_after_spot(spot_date, expiry_years + std::min(static_cast<double>(i), term_years));
        const auto factor = discount(paid);
        if (!factor)
            return std::unexpected(factor.error());
        annuity += static_cast<double>((paid - previous).count()) / accrual_basis * *factor;
        last = *factor;
        previous = paid;
    }
    if (!(annuity > 0.0))
        return std::unexpected(context + ": the fixed leg's annuity is not above zero");
    return (*first - last) / annuity;
}

}
