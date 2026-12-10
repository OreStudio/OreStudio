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
#include "ores.analytics.quant/service/latent_surface_start.hpp"
#include "ores.analytics.quant/math/return_moments.hpp"
#include <algorithm>
#include <cmath>
#include <format>

namespace ores::analytics::quant::service {

namespace {

constexpr double eta_floor = 0.01;
constexpr double eta_ceiling = 1.4;
constexpr double rho_bound = 0.99;
constexpr double butterfly_margin = 0.99;

bool positive_finite_variance(double x) noexcept {
    return x > 0.0 && std::isfinite(x);
}

}

double forecast_variance(const domain::volatility_state& state, double years) noexcept {
    const double kt = state.reversion * years;
    if (!(kt > 0.0))
        return state.variance;
    return state.long_run_variance +
           (state.variance - state.long_run_variance) * -std::expm1(-kt) / kt;
}

std::expected<ssvi_parameters, std::string>
start_from_law(const domain::volatility_state& state,
               std::span<const latent_surface_expiry> expiries,
               const latent_surface_start_settings& settings) {
    if (!positive_finite_variance(state.variance) ||
        !positive_finite_variance(state.long_run_variance))
        return std::unexpected("The volatility state's variances must be positive and finite.");
    if (!(state.reversion >= 0.0) || !std::isfinite(state.reversion))
        return std::unexpected("The volatility state's reversion must be finite and not negative.");
    if (expiries.empty())
        return std::unexpected("A surface needs at least one expiry.");

    ssvi_parameters start;
    start.gamma = 0.5;
    double slope = 0.0;
    double curvature = 0.0;
    double previous = 0.0;
    for (const auto& expiry : expiries) {
        if (!(expiry.years > previous) || !std::isfinite(expiry.years))
            return std::unexpected(std::format(
                "The expiry '{}' does not come after the one before it.", expiry.expiry_id));
        previous = expiry.years;
        start.expiries.push_back(
            {.expiry_id = expiry.expiry_id,
             .years = expiry.years,
             .atm_total_variance = forecast_variance(state, expiry.years) * expiry.years});
        const auto shape = math::hold_in_gram_charlier_region(
            math::over_days({.skewness = state.skewness, .excess_kurtosis = state.excess_kurtosis},
                            expiry.years * settings.days_per_year,
                            settings.shape_decay));
        slope += shape.skewness / 3.0;
        curvature += shape.excess_kurtosis / 3.0;
    }
    const auto count = static_cast<double>(expiries.size());
    slope /= count;
    curvature /= count;
    // Gatheral and Jacquier's theta phi (1 + |rho|) < 4 is tightest at the longest expiry; taking
    // |rho| at its bound keeps it whatever rho the slope then gives.
    const double longest = start.expiries.back().atm_total_variance;
    const double butterfly = butterfly_margin * 4.0 / ((1.0 + rho_bound) * std::sqrt(longest));
    const double eta = std::min(
        std::clamp(
            std::sqrt(std::max(0.0, curvature + 2.0 * slope * slope)), eta_floor, eta_ceiling),
        butterfly);
    start.eta = eta;
    start.rho = std::clamp(slope / eta, -rho_bound, rho_bound);
    return start;
}


std::expected<double, std::string>
swaption_atm_normal_volatility(const domain::volatility_state& state,
                               math::swaption_pillar pillar) {
    if (!positive_finite_variance(state.variance) ||
        !positive_finite_variance(state.long_run_variance))
        return std::unexpected(
            std::string("The short rate's law states no positive, finite variance."));
    if (!(state.reversion >= 0.0) || !(state.level_reversion >= 0.0))
        return std::unexpected(std::string("The short rate's law reverts at a negative speed."));
    const auto factor = math::projection_factor(
        pillar,
        {.model = math::short_rate_model::hull_white, .mean_reversion = state.level_reversion});
    if (!factor)
        return std::unexpected(factor.error());
    return std::sqrt(forecast_variance(state, pillar.expiry_years)) * *factor;
}

std::expected<ssvi_parameters, std::string>
start_swaption_tenor(const domain::volatility_state& state,
                     std::span<const latent_surface_expiry> expiries,
                     double term_years) {
    if (expiries.empty())
        return std::unexpected(std::string("A swaption surface needs at least one expiry."));
    ssvi_parameters start;
    start.gamma = 0.5;
    start.rho = 0.0;
    start.eta = eta_floor;
    double previous = 0.0;
    for (const auto& expiry : expiries) {
        if (!(expiry.years > previous) || !std::isfinite(expiry.years))
            return std::unexpected(std::format(
                "The expiry '{}' does not come after the one before it.", expiry.expiry_id));
        previous = expiry.years;
        const auto vol = swaption_atm_normal_volatility(
            state, {.expiry_years = expiry.years, .term_years = term_years});
        if (!vol)
            return std::unexpected(vol.error());
        start.expiries.push_back({.expiry_id = expiry.expiry_id,
                                  .years = expiry.years,
                                  .atm_total_variance = *vol * *vol * expiry.years});
    }
    return start;
}

}
