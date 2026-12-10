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

constexpr std::size_t expansion_steps = 512;
constexpr std::size_t least_segment_steps = 16;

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

/**
 * The smile from the expansion's three integrals at an expiry, with the independent part's
 * skewness and kurtosis over the expiry's days.
 */
law_smile smile_from_integrals(const domain::volatility_state& state,
                               double atm,
                               double years,
                               double c_x_xi,
                               double c_xi_xi,
                               double c_mu,
                               const latent_surface_start_settings& settings) {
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
    if (!(years > 0.0 && std::isfinite(years)))
        return std::unexpected("An expiry must be a positive, finite number of years.");
    const std::array<latent_surface_expiry, 1> one{{{.expiry_id = "the expiry", .years = years}}};
    auto law = surface_law::make(one);
    if (!law)
        return std::unexpected(law.error());
    if (auto read = law->read(state, settings); !read)
        return std::unexpected(read.error());
    return law->smiles().front();
}

essvi_slice match_essvi_slice(const law_smile& smile, double years) noexcept {
    const double theta = smile.atm_variance * years;
    const double root = std::sqrt(theta * years);
    const double rho_psi = 2.0 * smile.skew * root;
    const double psi = std::max(
        std::sqrt(std::max(0.0, 8.0 * smile.curvature * theta * root + 2.0 * rho_psi * rho_psi)),
        std::abs(rho_psi) / essvi_rho_bound);
    return hold_essvi_slice({.theta = theta, .rho = psi > 0.0 ? rho_psi / psi : 0.0, .psi = psi},
                            std::nullopt);
}

std::expected<surface_law, std::string>
surface_law::make(std::span<const latent_surface_expiry> expiries) {
    if (expiries.empty())
        return std::unexpected("A surface needs at least one expiry.");
    double previous = 0.0;
    for (const auto& expiry : expiries) {
        if (auto checked = check_expiry(expiry, previous); !checked)
            return std::unexpected(checked.error());
        previous = expiry.years;
    }

    surface_law law;
    const double longest_step = expiries.back().years / static_cast<double>(expansion_steps);
    std::size_t nodes = 1;
    previous = 0.0;
    for (const auto& expiry : expiries) {
        const double span = expiry.years - previous;
        // The tolerance keeps rounding from adding a step to a span that is an exact multiple of
        // the longest step, so one expiry alone keeps its 512.
        auto steps = std::max(least_segment_steps,
                              static_cast<std::size_t>(std::ceil(span / longest_step - 1e-9)));
        steps += steps % 2;
        law.segment_steps_.push_back(steps);
        nodes += steps;
        law.ends_.push_back(nodes - 1);
        law.years_.push_back(expiry.years);
        law.held_.push_back({.expiry_id = expiry.expiry_id, .years = expiry.years, .slice = {}});
        previous = expiry.years;
    }
    for (auto* column : {&law.own_weight_,
                         &law.onward_weight_,
                         &law.xi_root_,
                         &law.xi_three_halves_,
                         &law.xi_squared_,
                         &law.memory_})
        column->resize(nodes);
    for (std::size_t i = 0; i < domain::most_variance_factors; ++i) {
        law.step_decay_[i].resize(nodes);
        law.step_kernel_[i].resize(nodes);
    }
    // Simpson's rule on each span: h/3 times 1, 4, 2, ..., 4, 1. A node that closes a span
    // also opens the next, so it keeps the next span's first weight apart: an expiry that
    // closes there does not read it.
    std::size_t m = 0;
    previous = 0.0;
    for (std::size_t s = 0; s < law.years_.size(); ++s) {
        const auto steps = law.segment_steps_[s];
        const double h = (law.years_[s] - previous) / static_cast<double>(steps);
        law.onward_weight_[m] = h / 3.0;
        for (std::size_t l = 1; l <= steps; ++l) {
            ++m;
            law.own_weight_[m] = (l == steps ? 1.0 : (l % 2 == 1 ? 4.0 : 2.0)) * h / 3.0;
        }
        previous = law.years_[s];
    }
    law.smiles_.resize(expiries.size());
    law.slices_.resize(expiries.size());
    return law;
}

std::expected<void, std::string> surface_law::read(const domain::volatility_state& state,
                                                   const latent_surface_start_settings& settings) {
    if (auto checked = check_state(state); !checked)
        return std::unexpected(checked.error());
    if (state.backbone != 1.0)
        return std::unexpected("The forward variance expansion reads the log of a price, so the "
                               "volatility state's backbone must be one.");
    for (std::size_t j = 0; j < years_.size(); ++j) {
        smiles_[j].atm_variance = forecast_variance(state, years_[j]);
        if (!positive_finite_variance(smiles_[j].atm_variance))
            return std::unexpected(
                std::format("The volatility state forecasts no positive variance to '{}'.",
                            held_[j].expiry_id));
    }
    const auto factors = state.active();
    const std::size_t count = factors.size();
    std::array<double, domain::most_variance_factors> covariance{};
    for (std::size_t i = 0; i < count; ++i)
        covariance[i] = factors[i].correlation * factors[i].volatility_of_variance;

    // The forward curve along the grid. Each factor's e^(-k t) and each B_j(u) =
    // int_0^u xi^{3/2} e^(-k_j (u - t)) dt step by the decay of the step they cross. B_j steps
    // by trapezoids: its error grows with u from zero, so it is smallest at the short expiries
    // whose curvature cancels most, and the surface's smiles stay within 2e-4 of each expiry
    // read alone.
    std::array<double, domain::most_variance_factors> decayed{};
    std::array<double, domain::most_variance_factors> spot_memory{};
    decayed.fill(1.0);
    const auto set_node = [&](std::size_t m, double t) -> std::expected<double, std::string> {
        double xi = 0.0;
        for (std::size_t i = 0; i < count; ++i)
            xi += factors[i].long_run_variance +
                  (factors[i].variance - factors[i].long_run_variance) * decayed[i];
        if (!(xi > 0.0 && std::isfinite(xi)))
            return std::unexpected(std::format(
                "The volatility state forecasts no positive forward variance {:.6f} years ahead.",
                t));
        xi_root_[m] = std::sqrt(xi);
        xi_three_halves_[m] = xi * xi_root_[m];
        xi_squared_[m] = xi * xi;
        return xi_three_halves_[m];
    };
    auto first = set_node(0, 0.0);
    if (!first)
        return std::unexpected(first.error());
    double previous = *first;
    memory_[0] = 0.0;
    std::size_t m = 0;
    double start = 0.0;
    for (std::size_t s = 0; s < years_.size(); ++s) {
        const double h = (years_[s] - start) / static_cast<double>(segment_steps_[s]);
        std::array<double, domain::most_variance_factors> decay{};
        std::array<double, domain::most_variance_factors> kernel{};
        for (std::size_t i = 0; i < count; ++i) {
            decay[i] = std::exp(-factors[i].reversion * h);
            kernel[i] = decayed_span(factors[i].reversion, h);
        }
        for (std::size_t step = 1; step <= segment_steps_[s]; ++step) {
            ++m;
            for (std::size_t i = 0; i < count; ++i)
                decayed[i] *= decay[i];
            auto current = set_node(m, start + static_cast<double>(step) * h);
            if (!current)
                return std::unexpected(current.error());
            double memory = 0.0;
            for (std::size_t i = 0; i < count; ++i) {
                spot_memory[i] =
                    decay[i] * spot_memory[i] + 0.5 * h * (decay[i] * previous + *current);
                memory += covariance[i] * spot_memory[i];
                step_decay_[i][m] = decay[i];
                step_kernel_[i][m] = kernel[i];
            }
            memory_[m] = memory;
            previous = *current;
        }
        start = years_[s];
    }

    // Each expiry's integrals by Simpson's rule, from the expiry back to now, with G_i(T - t)
    // stepped back by the decay and span of the step it crosses.
    for (std::size_t j = 0; j < years_.size(); ++j) {
        const double years = years_[j];
        const double atm = smiles_[j].atm_variance;
        const std::size_t end = ends_[j];
        std::array<double, domain::most_variance_factors> g{};
        double c_x_xi = 0.0;
        double c_xi_xi = 0.0;
        double c_mu = 0.0;
        for (std::size_t n = end;; --n) {
            const double weight = own_weight_[n] + (n < end ? onward_weight_[n] : 0.0);
            // sum_ik rho_ik w_i w_k G_i G_k, with one correlation off the diagonal, is
            // (1 - rho) sum_i (w_i G_i)^2 + rho (sum_i w_i G_i)^2.
            double a = 0.0;
            double squares = 0.0;
            double sum = 0.0;
            for (std::size_t i = 0; i < count; ++i) {
                a += covariance[i] * g[i];
                const double moved = factors[i].volatility_of_variance * g[i];
                squares += moved * moved;
                sum += moved;
            }
            const double q =
                (1.0 - state.factor_correlation) * squares + state.factor_correlation * sum * sum;
            c_x_xi += weight * xi_three_halves_[n] * a;
            c_xi_xi += weight * xi_squared_[n] * q;
            c_mu += weight * 1.5 * xi_root_[n] * a * memory_[n];
            if (n == 0)
                break;
            for (std::size_t i = 0; i < count; ++i)
                g[i] = step_decay_[i][n] * g[i] + step_kernel_[i][n];
        }
        smiles_[j] = smile_from_integrals(state, atm, years, c_x_xi, c_xi_xi, c_mu, settings);
        held_[j].slice = match_essvi_slice(smiles_[j], years);
    }
    hold_essvi_surface(held_);
    for (std::size_t j = 0; j < held_.size(); ++j)
        slices_[j] = held_[j].slice;
    return {};
}

std::expected<essvi_surface, std::string>
start_from_law(const domain::volatility_state& state,
               std::span<const latent_surface_expiry> expiries,
               const latent_surface_start_settings& settings) {
    if (auto checked = check_state(state); !checked)
        return std::unexpected(checked.error());
    auto law = surface_law::make(expiries);
    if (!law)
        return std::unexpected(law.error());
    if (auto read = law->read(state, settings); !read)
        return std::unexpected(read.error());
    essvi_surface surface;
    surface.expiries.assign(law->expiries().begin(), law->expiries().end());
    return surface;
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

std::expected<essvi_surface, std::string>
start_swaption_tenor(const domain::volatility_state& state,
                     std::span<const latent_surface_expiry> expiries,
                     double term_years) {
    if (expiries.empty())
        return std::unexpected(std::string("A surface needs at least one expiry."));
    essvi_surface surface;
    surface.expiries.reserve(expiries.size());
    double previous = 0.0;
    double previous_theta = 0.0;
    for (const auto& expiry : expiries) {
        if (auto checked = check_expiry(expiry, previous); !checked)
            return std::unexpected(checked.error());
        previous = expiry.years;
        const auto vol = swaption_atm_normal_volatility(
            state, {.expiry_years = expiry.years, .term_years = term_years});
        if (!vol)
            return std::unexpected(vol.error());
        const double theta = *vol * *vol * expiry.years;
        if (!std::isfinite(theta) || !(theta > previous_theta))
            return std::unexpected(std::format(
                "The ATM total variance of '{}' does not rise from the expiry before it.",
                expiry.expiry_id));
        previous_theta = theta;
        // Psi zero asks for the flattest smile: hold_essvi_surface lifts it to its floor.
        surface.expiries.push_back({.expiry_id = expiry.expiry_id,
                                    .years = expiry.years,
                                    .slice = {.theta = theta, .rho = 0.0, .psi = 0.0}});
    }
    hold_essvi_surface(surface.expiries);
    return surface;
}

}
