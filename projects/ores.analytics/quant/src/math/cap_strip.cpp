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
#include "ores.analytics.quant/math/forward_swap_rate.hpp"
#include "ores.analytics.quant/math/normal.hpp"
#include <algorithm>
#include <cmath>
#include <format>

namespace ores::analytics::quant::math {

namespace {

/// A time value below this, per unit of weight, is not quoted: a hundredth of a basis point of
/// running premium. A cap or floor that far from the money carries too little volatility for a
/// pricer to strip back from its price, and no market quotes it.
constexpr double least_time_value = 1e-6;
/// Where the flat volatility search stops: a bracket narrower than this part of its upper end.
constexpr double volatility_tolerance = 1e-12;
constexpr int most_bisections = 200;
constexpr int most_doublings = 64;

/// One caplet's time value at a normal total variance, per unit of its weight.
double caplet_time_value(const caplet_period& c, double strike, double total_variance) {
    return bachelier_call(c.forward, strike, total_variance) - std::max(c.forward - strike, 0.0);
}

double flat_time_value(std::span<const caplet_period> strip, double volatility, double strike) {
    double value = 0.0;
    for (const auto& c : strip)
        value += c.weight * caplet_time_value(c, strike, volatility * volatility * c.fixing_years);
    return value;
}

}

std::size_t caplet_count(double maturity_years, double index_years, caplet_rate rate) noexcept {
    const auto periods = std::lround(maturity_years / index_years);
    if (rate == caplet_rate::compounded_overnight)
        return periods > 0 ? static_cast<std::size_t>(periods) : 0;
    return periods > 1 ? static_cast<std::size_t>(periods - 1) : 0;
}

std::expected<void, std::string> fill_cap_strip(std::span<const fx_curve_point> curve,
                                                std::chrono::year_month_day spot_date,
                                                double maturity_years,
                                                double index_years,
                                                caplet_rate rate,
                                                std::span<caplet_period> out) {
    if (!(index_years > 0.0) || !std::isfinite(index_years))
        return std::unexpected(
            std::format("An index of {} years is not positive and finite.", index_years));
    if (!(maturity_years > 0.0) || !std::isfinite(maturity_years))
        return std::unexpected(
            std::format("A cap of {} years is not positive and finite.", maturity_years));
    const bool overnight = rate == caplet_rate::compounded_overnight;
    const auto count = caplet_count(maturity_years, index_years, rate);
    if (count == 0)
        return std::unexpected(
            std::format("A {}Y cap on a {}Y index holds no caplet: its maturity "
                        "rounds to {} period(s) of the index, and a cap needs {}.",
                        maturity_years,
                        index_years,
                        std::lround(maturity_years / index_years),
                        overnight ? "one" : "two"));
    if (out.size() != count)
        return std::unexpected(std::format(
            "A {}Y cap holds {} caplet(s), not {}.", maturity_years, count, out.size()));
    const auto context = std::format("the {}Y cap", maturity_years);
    const std::size_t first = overnight ? 0 : 1;
    auto start = date_after_spot(spot_date, index_years * static_cast<double>(first));
    auto opening = held_discount_factor(curve, spot_date, start, context);
    if (!opening)
        return std::unexpected(opening.error());
    for (std::size_t i = 0; i < count; ++i) {
        const double begins = index_years * static_cast<double>(i + first);
        const double fixing = overnight ? begins + index_years / 3.0 : begins;
        const auto end = date_after_spot(spot_date, begins + index_years);
        const auto closing = held_discount_factor(curve, spot_date, end, context);
        if (!closing)
            return std::unexpected(closing.error());
        const double accrual = static_cast<double>((end - start).count()) / accrual_days_per_year;
        out[i] = {.fixing_years = fixing,
                  .forward = (*opening / *closing - 1.0) / accrual,
                  .weight = accrual * *closing};
        start = end;
        opening = closing;
    }
    return {};
}

double cap_atm_strike(std::span<const caplet_period> strip) noexcept {
    double annuity = 0.0;
    double floating = 0.0;
    for (const auto& c : strip) {
        annuity += c.weight;
        floating += c.weight * c.forward;
    }
    return floating / annuity;
}

double bachelier_call(double forward, double strike, double total_variance) noexcept {
    const double money = forward - strike;
    if (!(total_variance > 0.0))
        return std::max(money, 0.0);
    const double deviation = std::sqrt(total_variance);
    const double d = money / deviation;
    return money * normal_cdf(d) + deviation * normal_pdf(d);
}

double cap_time_value(std::span<const caplet_period> strip,
                      std::span<const double> total_variances,
                      double strike) noexcept {
    double value = 0.0;
    for (std::size_t i = 0; i < strip.size(); ++i) {
        const auto& c = strip[i];
        value += c.weight * caplet_time_value(c, strike, total_variances[i]);
    }
    return value;
}

std::expected<double, std::string> cap_flat_normal_volatility(
    std::span<const caplet_period> strip, std::span<const double> total_variances, double strike) {
    if (total_variances.size() != strip.size())
        return std::unexpected(std::format("A cap of {} caplet(s) has {} total variance(s).",
                                           strip.size(),
                                           total_variances.size()));
    double weights = 0.0;
    for (std::size_t i = 0; i < strip.size(); ++i) {
        if (!(total_variances[i] >= 0.0) || !std::isfinite(total_variances[i]))
            return std::unexpected(
                std::format("Caplet {} has a total variance of {}, which is not a variance.",
                            i,
                            total_variances[i]));
        weights += strip[i].weight;
    }
    const double target = cap_time_value(strip, total_variances, strike);
    if (!(target > least_time_value * weights))
        return std::unexpected(std::format(
            "A cap struck at {} has a time value of {}, too small to hold a volatility.",
            strike,
            target));
    double low = 0.0;
    double high = 0.01;
    for (int i = 0; flat_time_value(strip, high, strike) < target; ++i) {
        if (i == most_doublings)
            return std::unexpected(
                std::format("No flat volatility gives a cap struck at {} its time value.", strike));
        low = high;
        high *= 2.0;
    }
    for (int i = 0; i < most_bisections && high - low > volatility_tolerance * high; ++i) {
        const double middle = 0.5 * (low + high);
        if (flat_time_value(strip, middle, strike) < target)
            low = middle;
        else
            high = middle;
    }
    return 0.5 * (low + high);
}

}
