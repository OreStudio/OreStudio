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

/// The relative gap below which two numbers of a slice are read as one, on reading a bound.
constexpr double comparison_tolerance = 1e-12;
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
 * How the law reads an expiry from the expansion's three integrals, with the independent part's
 * skewness and kurtosis over the expiry's days.
 *
 * A price's smile is in Black volatility over log-moneyness. A rate's is in Bachelier volatility
 * over the strike's distance from the forward: the expansion of a Bachelier price in the same
 * integrals, by the heat equation in place of Black's, gives the same curvature and the first
 * order of the skew alone, since the second order of a price's skew comes from the drift of its
 * log.
 */
law_reading reading_from_integrals(const domain::volatility_state& state,
                                   double atm,
                                   double years,
                                   double c_x_xi,
                                   double c_xi_xi,
                                   double c_mu,
                                   bool normal,
                                   const latent_surface_start_settings& settings) {
    const double v = atm * years;
    const double sigma = std::sqrt(atm);
    law_reading reading;
    const double drift_order =
        normal ? 0.0 : (4.0 * c_mu * v - 3.0 * c_x_xi * c_x_xi) / (8.0 * v * v * v);
    reading.expansion_skew = sigma * (c_x_xi / (2.0 * v * v) + drift_order);
    reading.expansion_curvature =
        sigma * (4.0 * c_mu * v + c_xi_xi * v - 6.0 * c_x_xi * c_x_xi) / (8.0 * v * v * v * v);
    const auto over =
        math::over_days({.skewness = state.skewness, .excess_kurtosis = state.excess_kurtosis},
                        years * settings.days_per_year);
    const auto shape = math::hold_in_gram_charlier_region(over);
    if (shape.skewness != over.skewness || shape.excess_kurtosis != over.excess_kurtosis)
        reading.held_by |= static_cast<std::uint8_t>(law_bound::gram_charlier);
    reading.skewness = shape.skewness;
    reading.excess_kurtosis = shape.excess_kurtosis;
    reading.smile = {.atm_variance = atm,
                     .skew = reading.expansion_skew + shape.skewness / (6.0 * std::sqrt(years)),
                     .curvature = reading.expansion_curvature +
                                  shape.excess_kurtosis / (24.0 * sigma * years)};
    return reading;
}

/**
 * The slice with a smile's level, skew and curvature, with psi at least what the skew needs
 * inside essvi_rho_bound, and the bounds that set psi.
 */
essvi_slice matched_slice(const law_smile& smile, double years, std::uint8_t& bits) noexcept {
    const double theta = smile.atm_variance * years;
    const double root = std::sqrt(theta * years);
    const double rho_psi = 2.0 * smile.skew * root;
    const double squared = 8.0 * smile.curvature * theta * root + 2.0 * rho_psi * rho_psi;
    if (squared < 0.0)
        bits |= static_cast<std::uint8_t>(law_bound::curvature_floor);
    const double curving = std::sqrt(std::max(0.0, squared));
    const double steepest = std::abs(rho_psi) / essvi_rho_bound;
    if (steepest > curving)
        bits |= static_cast<std::uint8_t>(law_bound::rho_bound);
    const double psi = std::max(curving, steepest);
    return {.theta = theta, .rho = psi > 0.0 ? rho_psi / psi : 0.0, .psi = psi};
}

bool same_slice(const essvi_slice& a, const essvi_slice& b) noexcept {
    const auto near = [](double x, double y) {
        return std::abs(x - y) <= comparison_tolerance * std::max({1.0, std::abs(x), std::abs(y)});
    };
    return near(a.theta, b.theta) && near(a.rho, b.rho) && near(a.psi, b.psi);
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
    return law->readings().front().smile;
}

essvi_slice match_essvi_slice(const law_smile& smile, double years) noexcept {
    std::uint8_t bits = 0;
    return hold_essvi_slice(matched_slice(smile, years, bits), std::nullopt);
}

std::array<smile_law_setting, 10>
smile_law_settings(const latent_surface_start_settings& settings) noexcept {
    constexpr std::string_view here = "ores.analytics.quant/src/service/latent_surface_start.cpp";
    constexpr std::string_view essvi = "ores.analytics.quant/service/essvi_surface.hpp";
    constexpr std::string_view moments = "ores.analytics.quant/math/return_moments.hpp";
    const auto bit = [](law_bound b) {
        return static_cast<std::uint8_t>(b);
    };
    return {{
        {.name = "days_per_year",
         .value = settings.days_per_year,
         .set_in = "ores.analytics.quant/service/latent_surface_start.hpp"},
        {.name = "expansion_order", .value = 2.0, .set_in = here},
        {.name = "expansion_steps", .value = static_cast<double>(expansion_steps), .set_in = here},
        {.name = "least_span_steps",
         .value = static_cast<double>(least_segment_steps),
         .set_in = here},
        {.name = "least_excess_kurtosis",
         .value = 0.0,
         .set_in = moments,
         .bound = bit(law_bound::gram_charlier)},
        {.name = "most_excess_kurtosis",
         .value = math::gram_charlier_most_excess_kurtosis,
         .set_in = moments,
         .bound = bit(law_bound::gram_charlier)},
        {.name = "rho_bound",
         .value = essvi_rho_bound,
         .set_in = essvi,
         .bound = bit(law_bound::rho_bound)},
        {.name = "psi_floor",
         .value = essvi_psi_floor,
         .set_in = essvi,
         .bound = bit(law_bound::psi_floor)},
        {.name = "butterfly_margin",
         .value = essvi_butterfly_margin,
         .set_in = essvi,
         .bound = bit(law_bound::butterfly)},
        {.name = "calendar_tolerance",
         .value = essvi_calendar_tolerance,
         .set_in = essvi,
         .bound = bit(law_bound::calendar)},
    }};
}

std::expected<surface_law, std::string>
surface_law::make(std::span<const latent_surface_expiry> expiries, law_underlying underlying) {
    if (expiries.empty())
        return std::unexpected("A surface needs at least one expiry.");
    double previous = 0.0;
    for (const auto& expiry : expiries) {
        if (auto checked = check_expiry(expiry, previous); !checked)
            return std::unexpected(checked.error());
        previous = expiry.years;
    }
    if (!underlying.normal_scales.empty()) {
        if (underlying.normal_scales.size() != expiries.size())
            return std::unexpected(std::format("A law of {} expiries reads {} normal scale(s).",
                                               expiries.size(),
                                               underlying.normal_scales.size()));
        for (const double scale : underlying.normal_scales)
            if (!(scale > 0.0 && std::isfinite(scale)))
                return std::unexpected("A normal scale must be positive and finite.");
    }

    surface_law law;
    law.ladder_ = underlying.ladder;
    law.scales_ = std::move(underlying.normal_scales);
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
    law.readings_.resize(expiries.size());
    law.slices_.resize(expiries.size());
    return law;
}

std::expected<void, std::string> surface_law::read(const domain::volatility_state& state,
                                                   const latent_surface_start_settings& settings,
                                                   std::span<const double> forwards) {
    if (auto checked = check_state(state); !checked)
        return std::unexpected(checked.error());
    if (scales_.empty() && state.backbone != 1.0)
        return std::unexpected("The forward variance expansion reads the log of a price, so the "
                               "volatility state's backbone must be one.");
    const bool backbone = !scales_.empty() && state.backbone != 0.0;
    if (backbone) {
        if (forwards.size() != years_.size())
            return std::unexpected(std::format(
                "A rate whose backbone is {} reads its smile at each expiry's forward, and {} "
                "forward(s) are given for {} expiries.",
                state.backbone,
                forwards.size(),
                years_.size()));
        for (const double forward : forwards)
            if (!(forward > 0.0 && std::isfinite(forward)))
                return std::unexpected(std::format(
                    "A rate whose backbone is {} reads its smile at a positive, finite forward.",
                    state.backbone));
    }
    for (std::size_t j = 0; j < years_.size(); ++j) {
        readings_[j].smile.atm_variance = forecast_variance(state, years_[j]);
        if (!positive_finite_variance(readings_[j].smile.atm_variance))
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
        const double atm = readings_[j].smile.atm_variance;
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
        auto& reading = readings_[j];
        if (scales_.empty()) {
            reading =
                reading_from_integrals(state, atm, years, c_x_xi, c_xi_xi, c_mu, false, settings);
        } else {
            // The expiry's underlying moves as the rate does, times its scale: its variance by the
            // square, and each integral by the power of the variance it carries.
            const double f = scales_[j];
            const double f2 = f * f;
            reading = reading_from_integrals(state,
                                             f2 * atm,
                                             years,
                                             f2 * f * c_x_xi,
                                             f2 * f2 * c_xi_xi,
                                             f2 * f2 * c_mu,
                                             true,
                                             settings);
            if (backbone) {
                const double beta = state.backbone;
                const double sigma = std::sqrt(reading.smile.atm_variance);
                const double forward = forwards[j];
                reading.backbone_skew = beta * sigma / (2.0 * forward);
                reading.backbone_curvature =
                    sigma * beta * (beta - 2.0) / (12.0 * forward * forward);
                reading.smile.skew += reading.backbone_skew;
                reading.smile.curvature += reading.backbone_curvature;
            }
        }
        reading.matched = matched_slice(reading.smile, years, reading.held_by);
        const auto alone = hold_essvi_slice(reading.matched, std::nullopt);
        const double floor = essvi_psi_floor * std::sqrt(alone.theta);
        if (alone.psi > reading.matched.psi && alone.psi <= floor * (1.0 + comparison_tolerance))
            reading.held_by |= static_cast<std::uint8_t>(law_bound::psi_floor);
        if (alone.psi < std::max(reading.matched.psi, floor) * (1.0 - comparison_tolerance))
            reading.held_by |= static_cast<std::uint8_t>(law_bound::butterfly);
        reading.held = alone;
        held_[j].slice = alone;
    }
    hold_essvi_surface(held_, ladder_);
    for (std::size_t j = 0; j < held_.size(); ++j) {
        if (!same_slice(readings_[j].held, held_[j].slice))
            readings_[j].held_by |= static_cast<std::uint8_t>(law_bound::calendar);
        readings_[j].held = held_[j].slice;
        slices_[j] = held_[j].slice;
    }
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

std::expected<surface_law, std::string> swaption_tenor_law(
    std::span<const latent_surface_expiry> expiries, double term_years, double level_reversion) {
    // The expiries are checked before the projection reads them, so a bad expiry is refused in
    // the law's words rather than the projection's.
    double previous = 0.0;
    for (const auto& expiry : expiries) {
        if (auto checked = check_expiry(expiry, previous); !checked)
            return std::unexpected(checked.error());
        previous = expiry.years;
    }
    law_underlying underlying{.ladder = expiry_ladder::own_underlyings, .normal_scales = {}};
    underlying.normal_scales.reserve(expiries.size());
    for (const auto& expiry : expiries) {
        const auto factor = math::projection_factor(
            {.expiry_years = expiry.years, .term_years = term_years},
            {.model = math::short_rate_model::hull_white, .mean_reversion = level_reversion});
        if (!factor)
            return std::unexpected(factor.error());
        underlying.normal_scales.push_back(*factor);
    }
    return surface_law::make(expiries, std::move(underlying));
}

std::expected<essvi_surface, std::string>
start_swaption_tenor(const domain::volatility_state& state,
                     std::span<const latent_surface_expiry> expiries,
                     double term_years,
                     std::span<const double> forwards) {
    if (auto checked = check_state(state); !checked)
        return std::unexpected(checked.error());
    auto law = swaption_tenor_law(expiries, term_years, state.level_reversion);
    if (!law)
        return std::unexpected(law.error());
    if (auto read = law->read(state, {}, forwards); !read)
        return std::unexpected(read.error());
    essvi_surface surface{.expiries = {}, .ladder = expiry_ladder::own_underlyings};
    surface.expiries.assign(law->expiries().begin(), law->expiries().end());
    return surface;
}

}
