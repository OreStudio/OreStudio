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
#include <array>
#include <cmath>
#include <format>

namespace ores::analytics::quant::service {

namespace {

constexpr double eta_floor = 0.01;
constexpr double eta_ceiling = 1.4;
constexpr double rho_bound = 0.99;
constexpr double butterfly_margin = 0.99;
constexpr int expansion_steps = 512;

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

/// The time a factor reverting at speed k spends at its forward variance over a span: the
/// integral of e^(-k s) over it.
double decayed_span(double k, double span) noexcept {
    return k > 0.0 ? -std::expm1(-k * span) / k : span;
}

/// The variance the state forecasts for the instant t years ahead.
double forward_variance(const domain::volatility_state& state, double t) noexcept {
    double sum = 0.0;
    for (const auto& f : state.active())
        sum +=
            f.long_run_variance + (f.variance - f.long_run_variance) * std::exp(-f.reversion * t);
    return sum;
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

std::expected<law_smile, std::string>
smile_from_law(const domain::volatility_state& state,
               double years,
               const latent_surface_start_settings& settings) {
    if (auto checked = check_state(state); !checked)
        return std::unexpected(checked.error());
    if (state.backbone != 1.0)
        return std::unexpected("The forward variance expansion reads the log of a price, so the "
                               "volatility state's backbone must be one.");
    if (!(years > 0.0 && std::isfinite(years)))
        return std::unexpected("An expiry must be a positive, finite number of years.");
    const double atm = forecast_variance(state, years);
    if (!positive_finite_variance(atm))
        return std::unexpected(
            std::string("The volatility state forecasts no positive variance to the expiry."));

    const auto factors = state.active();
    std::array<double, domain::most_variance_factors> covariance{};
    for (std::size_t i = 0; i < factors.size(); ++i)
        covariance[i] = factors[i].correlation * factors[i].volatility_of_variance;
    const auto correlation = [&](std::size_t i, std::size_t j) {
        return i == j ? 1.0 : state.factor_correlation;
    };

    // Trapezoids over the expiry. Each B_j(u) = int_0^u xi^{3/2} e^(-k_j (u - t)) dt steps by
    // its own decay, so C^mu costs one pass.
    const double h = years / expansion_steps;
    std::array<double, domain::most_variance_factors> spot_memory{};
    double c_x_xi = 0.0;
    double c_xi_xi = 0.0;
    double c_mu = 0.0;
    double previous = 0.0;
    for (int m = 0; m <= expansion_steps; ++m) {
        const double t = m * h;
        const double xi = forward_variance(state, t);
        if (!(xi > 0.0 && std::isfinite(xi)))
            return std::unexpected(std::format(
                "The volatility state forecasts no positive forward variance {:.4f} years ahead.",
                t));
        const double xi_15 = xi * std::sqrt(xi);
        std::array<double, domain::most_variance_factors> g{};
        double a = 0.0;
        double memory = 0.0;
        for (std::size_t i = 0; i < factors.size(); ++i) {
            g[i] = decayed_span(factors[i].reversion, years - t);
            a += covariance[i] * g[i];
            if (m > 0) {
                const double decay = std::exp(-factors[i].reversion * h);
                spot_memory[i] = decay * spot_memory[i] + 0.5 * h * (decay * previous + xi_15);
            }
            memory += covariance[i] * spot_memory[i];
        }
        double q = 0.0;
        for (std::size_t i = 0; i < factors.size(); ++i)
            for (std::size_t j = 0; j < factors.size(); ++j)
                q += correlation(i, j) * factors[i].volatility_of_variance *
                     factors[j].volatility_of_variance * g[i] * g[j];
        const double weight = (m == 0 || m == expansion_steps) ? 0.5 * h : h;
        c_x_xi += weight * xi_15 * a;
        c_xi_xi += weight * xi * xi * q;
        c_mu += weight * 1.5 * std::sqrt(xi) * a * memory;
        previous = xi_15;
    }

    const double v = atm * years;
    const double sigma = std::sqrt(atm);
    law_smile smile{.atm_variance = atm,
                    .skew = sigma * (c_x_xi / (2.0 * v * v) +
                                     (4.0 * c_mu * v - 3.0 * c_x_xi * c_x_xi) / (8.0 * v * v * v)),
                    .curvature = sigma * (4.0 * c_mu * v + c_xi_xi * v - 6.0 * c_x_xi * c_x_xi) /
                                 (8.0 * v * v * v * v)};
    const auto shape = math::hold_in_gram_charlier_region(
        math::over_days({.skewness = state.skewness, .excess_kurtosis = state.excess_kurtosis},
                        years * settings.days_per_year));
    smile.skew += shape.skewness / (6.0 * std::sqrt(years));
    smile.curvature += shape.excess_kurtosis / (24.0 * sigma * years);
    return smile;
}

essvi_slice match_essvi_slice(const law_smile& smile, double years) noexcept {
    const double theta = smile.atm_variance * years;
    const double root = std::sqrt(theta * years);
    const double rho_psi = 2.0 * smile.skew * root;
    double psi =
        std::sqrt(std::max(0.0, 8.0 * smile.curvature * theta * root + 2.0 * rho_psi * rho_psi));
    psi = std::max({psi, std::abs(rho_psi) / rho_bound, eta_floor * std::sqrt(theta)});
    const double rho = psi > 0.0 ? std::clamp(rho_psi / psi, -rho_bound, rho_bound) : 0.0;
    const double wing = 1.0 + std::abs(rho);
    psi = std::min(
        {psi, butterfly_margin * 4.0 / wing, butterfly_margin * std::sqrt(4.0 * theta / wing)});
    return {.theta = theta, .rho = rho, .psi = psi};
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
        const auto smile = smile_from_law(state, expiry.years, settings);
        if (!smile)
            return std::unexpected(smile.error());
        const auto slice = match_essvi_slice(*smile, expiry.years);
        const double root = std::sqrt(slice.theta);
        slope += slice.rho * slice.psi / root;
        curvature += slice.psi * slice.psi / slice.theta;
    }
    const auto count = static_cast<double>(expiries.size());
    slope /= count;
    curvature /= count;
    // Gatheral and Jacquier's theta phi (1 + |rho|) < 4 is tightest at the longest expiry; taking
    // |rho| at its bound keeps it whatever rho the slope then gives.
    const double longest = start.expiries.back().atm_total_variance;
    const double butterfly = butterfly_margin * 4.0 / ((1.0 + rho_bound) * std::sqrt(longest));
    const double eta =
        std::min(std::clamp(std::sqrt(curvature), eta_floor, eta_ceiling), butterfly);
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
