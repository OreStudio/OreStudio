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

bool finite_not_negative(double x) noexcept {
    return x >= 0.0 && std::isfinite(x);
}

/// Why a state cannot start a surface, or nothing when it can.
std::expected<void, std::string> check_state(const domain::volatility_state& state) {
    if (state.factor_count == 0 || state.factor_count > domain::most_variance_factors)
        return std::unexpected(std::format("A volatility state carries one to {} variance factors.",
                                           domain::most_variance_factors));
    for (const auto& f : state.active()) {
        if (!std::isfinite(f.variance) || !finite_not_negative(f.long_run_variance))
            return std::unexpected("A variance factor's variance must be finite and its "
                                   "long-run variance finite and not negative.");
        if (!finite_not_negative(f.reversion))
            return std::unexpected(
                "A variance factor's reversion must be finite and not negative.");
        if (f.variance < 0.0 && !(f.reversion > 0.0))
            return std::unexpected("A variance factor below zero must revert.");
        if (!finite_not_negative(f.volatility_of_variance))
            return std::unexpected(
                "A variance factor's volatility of variance must be finite and not negative.");
        if (!(f.correlation >= -1.0 && f.correlation <= 1.0))
            return std::unexpected("A variance factor's correlation must lie in [-1, 1].");
    }
    if (!(state.factor_correlation >= -1.0 && state.factor_correlation <= 1.0))
        return std::unexpected("The volatility state's factor correlation must lie in [-1, 1].");
    if (!positive_finite_variance(state.variance()) ||
        !positive_finite_variance(state.long_run_variance()))
        return std::unexpected("The volatility state's variances must be positive and finite.");
    if (!(state.backbone >= 0.0 && state.backbone <= 1.0))
        return std::unexpected("The volatility state's backbone must lie in [0, 1].");
    if (!finite_not_negative(state.level_reversion))
        return std::unexpected(
            "The volatility state's level reversion must be finite and not negative.");
    return {};
}

/// Why an expiry cannot follow the one before it, or nothing when it can.
std::expected<void, std::string> check_expiry(const latent_surface_expiry& expiry,
                                              double previous) {
    if (!std::isfinite(expiry.years))
        return std::unexpected(
            std::format("The expiry '{}' is not a finite length.", expiry.expiry_id));
    if (!(expiry.years > previous))
        return std::unexpected(std::format("The expiry '{}' does not come after the one before it.",
                                           expiry.expiry_id));
    return {};
}

}

double forecast_variance(const domain::volatility_state& state, double years) noexcept {
    double sum = 0.0;
    for (const auto& f : state.active()) {
        const double kt = f.reversion * years;
        sum += kt > 0.0 ? f.long_run_variance +
                              (f.variance - f.long_run_variance) * -std::expm1(-kt) / kt :
                          f.variance;
    }
    return sum;
}

std::expected<ssvi_parameters, std::string>
start_from_law(const domain::volatility_state& state,
               std::span<const latent_surface_expiry> expiries,
               const latent_surface_start_settings& settings) {
    if (auto checked = check_state(state); !checked)
        return std::unexpected(checked.error());
    if (expiries.empty())
        return std::unexpected("A surface needs at least one expiry.");

    ssvi_parameters start;
    start.gamma = 0.5;
    double slope = 0.0;
    double curvature = 0.0;
    double previous = 0.0;
    for (const auto& expiry : expiries) {
        if (auto checked = check_expiry(expiry, previous); !checked)
            return std::unexpected(checked.error());
        previous = expiry.years;
        const double forecast = forecast_variance(state, expiry.years);
        if (!positive_finite_variance(forecast))
            return std::unexpected(std::format(
                "The volatility state forecasts no positive variance to '{}'.", expiry.expiry_id));
        start.expiries.push_back({.expiry_id = expiry.expiry_id,
                                  .years = expiry.years,
                                  .atm_total_variance = forecast * expiry.years});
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
    if (auto checked = check_state(state); !checked)
        return std::unexpected(checked.error());
    const auto factor = math::projection_factor(
        pillar,
        {.model = math::short_rate_model::hull_white, .mean_reversion = state.level_reversion});
    if (!factor)
        return std::unexpected(factor.error());
    const double forecast = forecast_variance(state, pillar.expiry_years);
    if (!positive_finite_variance(forecast))
        return std::unexpected(
            std::string("The volatility state forecasts no positive variance to the expiry."));
    return std::sqrt(forecast) * *factor;
}

std::expected<ssvi_parameters, std::string>
start_swaption_tenor(const domain::volatility_state& state,
                     std::span<const latent_surface_expiry> expiries,
                     double term_years) {
    if (expiries.empty())
        return std::unexpected(std::string("A surface needs at least one expiry."));
    ssvi_parameters start;
    start.gamma = 0.5;
    start.rho = 0.0;
    start.eta = eta_floor;
    double previous = 0.0;
    for (const auto& expiry : expiries) {
        if (auto checked = check_expiry(expiry, previous); !checked)
            return std::unexpected(checked.error());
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
