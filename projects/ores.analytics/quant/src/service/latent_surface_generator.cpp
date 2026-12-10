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
#include "ores.analytics.quant/service/latent_surface_generator.hpp"
#include "ores.analytics.quant/math/normal.hpp"
#include <algorithm>
#include <cmath>
#include <format>
#include <limits>
#include <numbers>
#include <optional>
#include <random>
#include <stdexcept>
#include <utility>

namespace ores::analytics::quant::service {

namespace {

constexpr double fixed_gamma = 0.5;
constexpr double curvature_bound = std::numbers::sqrt2;

/// A forward variance never reaches zero, so the ATM total variance keeps rising.
constexpr double variance_floor_fraction = 1e-6;

/// How far inside the butterfly bound at the longest expiry a published eta stays.
constexpr double published_butterfly_margin = 0.99;

/// The exact step of an Ornstein-Uhlenbeck process, so a large step keeps the stationary spread.
double step_ou(double x, double level, double reversion, double volatility, double dt, double z) {
    if (reversion <= 0.0)
        return x + volatility * std::sqrt(dt) * z;
    const double decay = std::exp(-reversion * dt);
    const double spread = volatility * std::sqrt((1.0 - decay * decay) / (2.0 * reversion));
    return level + (x - level) * decay + spread * z;
}

/// Whether x is a finite number of at least zero; a NaN is neither.
bool non_negative(double x) noexcept {
    return std::isfinite(x) && x >= 0.0;
}

std::expected<void, std::string> check_dynamics(const latent_surface_dynamics& d,
                                                std::size_t segments) {
    if (d.variance_reversion.size() != segments || d.variance_volatility.size() != segments)
        return std::unexpected(std::format(
            "The dynamics name {} reversion(s) and {} volatility(ies) of the forward variance, and "
            "the surface has {} segment(s).",
            d.variance_reversion.size(),
            d.variance_volatility.size(),
            segments));
    for (std::size_t j = 0; j < segments; ++j)
        if (!non_negative(d.variance_reversion[j]) || !non_negative(d.variance_volatility[j]))
            return std::unexpected(std::format(
                "Segment {} has a reversion or volatility that is negative or not a number.",
                j + 1));
    if (!non_negative(d.skew_reversion) || !non_negative(d.skew_volatility) ||
        !non_negative(d.curvature_reversion) || !non_negative(d.curvature_volatility))
        return std::unexpected(std::string("The skew or curvature driver has a reversion or "
                                           "volatility that is negative or not a number."));

    const auto size = static_cast<Eigen::Index>(segments + 3);
    const auto& c = d.correlation;
    if (c.rows() != size || c.cols() != size)
        return std::unexpected(std::format("The correlation is {}x{}; the underlying, {} "
                                           "segment(s), the skew and the curvature need {}x{}.",
                                           c.rows(),
                                           c.cols(),
                                           segments,
                                           size,
                                           size));
    if (!c.allFinite())
        return std::unexpected(std::string("The correlation holds an entry that is not a number."));
    for (Eigen::Index i = 0; i < size; ++i) {
        if (std::abs(c(i, i) - 1.0) > 1e-12)
            return std::unexpected(std::format("Correlation entry ({0},{0}) is not one.", i));
        for (Eigen::Index j = 0; j < i; ++j)
            if (std::abs(c(i, j) - c(j, i)) > 1e-12)
                return std::unexpected(
                    std::format("The correlation is not symmetric at ({},{}).", i, j));
    }
    return {};
}

}

std::expected<latent_surface_generator, std::string> latent_surface_generator::make(
    const ssvi_parameters& start, latent_surface_dynamics dynamics, double dt) {
    if (!(dt > 0.0))
        return std::unexpected(std::string("A step must be a positive year fraction."));
    const auto& expiries = start.expiries;
    if (expiries.empty())
        return std::unexpected(std::string("The surface has no expiry."));
    if (!(std::abs(start.rho) < 1.0))
        return std::unexpected(std::format("The skew {} is not inside (-1, 1).", start.rho));
    if (!(start.eta > 0.0 && start.eta < curvature_bound))
        return std::unexpected(
            std::format("The curvature {} is not inside (0, sqrt(2)).", start.eta));

    latent_surface_generator g;
    double years = 0.0;
    double theta = 0.0;
    for (const auto& e : expiries) {
        if (!(e.years > years))
            return std::unexpected(
                std::format("Expiry {} does not come after the one before it.", e.expiry_id));
        if (!(e.atm_total_variance > theta))
            return std::unexpected(
                std::format("The ATM total variance of {} does not rise from the expiry before it.",
                            e.expiry_id));
        const double segment = e.years - years;
        g.segment_years_.push_back(segment);
        g.variance_levels_.push_back((e.atm_total_variance - theta) / segment);
        years = e.years;
        theta = e.atm_total_variance;
    }

    if (auto checked = check_dynamics(dynamics, expiries.size()); !checked)
        return std::unexpected(checked.error());
    const Eigen::LLT<Eigen::MatrixXd> root(dynamics.correlation);
    if (root.info() != Eigen::Success)
        return std::unexpected(std::string("The correlation is not positive definite."));

    g.root_ = root.matrixL();
    g.dynamics_ = std::move(dynamics);
    g.dt_ = dt;
    g.deviations_.assign(g.variance_levels_.size(), 1.0);
    g.skew_driver_ = std::atanh(start.rho);
    g.skew_level_ = g.skew_driver_;
    g.curvature_driver_ = -std::log(curvature_bound / start.eta - 1.0);
    g.curvature_level_ = g.curvature_driver_;
    g.surface_.expiries = expiries;
    g.publish();
    return g;
}

std::size_t latent_surface_generator::factor_count() const noexcept {
    return deviations_.size() + 2;
}

const ssvi_parameters& latent_surface_generator::step(double underlying_shock,
                                                      std::span<const double> independent) {
    if (independent.size() != factor_count())
        throw std::invalid_argument(std::format(
            "A step reads {} independent normal(s), not {}.", factor_count(), independent.size()));
    Eigen::VectorXd e(static_cast<Eigen::Index>(factor_count() + 1));
    e(0) = underlying_shock;
    for (std::size_t i = 0; i < independent.size(); ++i)
        e(static_cast<Eigen::Index>(i + 1)) = independent[i];
    // The root is lower triangular with a unit first entry, so the first shock is the underlying's
    // own.
    const Eigen::VectorXd z = root_ * e;

    const double sqrt_dt = std::sqrt(dt_);
    // The deviation follows the square-root law the forward variance would at a fixed level,
    // scaled by the level: level times deviation moves as variance_volatility sqrt(variance).
    for (std::size_t j = 0; j < deviations_.size(); ++j) {
        const double d = deviations_[j];
        const double level = variance_levels_[j];
        const double next = d + dynamics_.variance_reversion[j] * (1.0 - d) * dt_ +
                            dynamics_.variance_volatility[j] * std::sqrt(d / level) * sqrt_dt *
                                z(static_cast<Eigen::Index>(j + 1));
        deviations_[j] = std::max(next, variance_floor_fraction);
    }
    const auto skew_index = static_cast<Eigen::Index>(deviations_.size() + 1);
    skew_driver_ = step_ou(skew_driver_,
                           skew_level_,
                           dynamics_.skew_reversion,
                           dynamics_.skew_volatility,
                           dt_,
                           z(skew_index));
    curvature_driver_ = step_ou(curvature_driver_,
                                curvature_level_,
                                dynamics_.curvature_reversion,
                                dynamics_.curvature_volatility,
                                dt_,
                                z(skew_index + 1));
    publish();
    return surface_;
}

std::expected<void, std::string>
latent_surface_generator::move_levels(std::span<const double> atm_total_variances) {
    if (atm_total_variances.size() != variance_levels_.size())
        return std::unexpected(std::format("A surface of {} expiries reverts toward {} level(s).",
                                           variance_levels_.size(),
                                           atm_total_variances.size()));
    double theta = 0.0;
    for (std::size_t j = 0; j < atm_total_variances.size(); ++j) {
        if (!(atm_total_variances[j] > theta) || !std::isfinite(atm_total_variances[j]))
            return std::unexpected(
                std::format("The level of {} does not rise from the expiry before it.",
                            surface_.expiries[j].expiry_id));
        theta = atm_total_variances[j];
    }
    theta = 0.0;
    for (std::size_t j = 0; j < atm_total_variances.size(); ++j) {
        variance_levels_[j] = (atm_total_variances[j] - theta) / segment_years_[j];
        theta = atm_total_variances[j];
    }
    return {};
}

const ssvi_parameters& latent_surface_generator::step(double underlying_shock,
                                                      math::rng_stream& stream) {
    std::normal_distribution<double> normal;
    std::vector<double> independent(factor_count());
    for (auto& x : independent)
        x = normal(stream);
    return step(underlying_shock, independent);
}

const ssvi_parameters& latent_surface_generator::surface() const noexcept {
    return surface_;
}

void latent_surface_generator::publish() {
    double theta = 0.0;
    for (std::size_t j = 0; j < deviations_.size(); ++j) {
        theta += variance_levels_[j] * deviations_[j] * segment_years_[j];
        surface_.expiries[j].atm_total_variance = theta;
    }
    surface_.rho = std::tanh(skew_driver_);
    // Eta below the square root of two keeps eta^2 (1 + |rho|) <= 4. Gatheral and Jacquier's other
    // condition, eta sqrt(theta) (1 + |rho|) < 4, binds at the longest expiry once its variance
    // rises, so eta is held below it there.
    const double butterfly =
        published_butterfly_margin * 4.0 / ((1.0 + std::abs(surface_.rho)) * std::sqrt(theta));
    surface_.eta = std::min(curvature_bound / (1.0 + std::exp(-curvature_driver_)), butterfly);
    surface_.gamma = fixed_gamma;
}

std::optional<std::string> contributor_noise_profile_error(const contributor_noise_profile& p) {
    for (const auto& [name, value] : {std::pair{"missing", p.missing_probability},
                                      std::pair{"stale", p.stale_probability},
                                      std::pair{"outlier", p.outlier_probability}})
        if (!(value >= 0.0 && value <= 1.0))
            return std::format("The {} probability {} is not inside [0, 1].", name, value);
    for (const auto& [name, value] : {std::pair{"noise", p.noise},
                                      std::pair{"wing widening", p.wing_widening},
                                      std::pair{"expiry widening", p.expiry_widening},
                                      std::pair{"quote step", p.quote_step},
                                      std::pair{"outlier size", p.outlier_size}})
        if (!non_negative(value))
            return std::format("The {} {} is negative or not a number.", name, value);
    if (!std::isfinite(p.bias))
        return std::string("The bias is not a number.");
    return std::nullopt;
}

contributor_observation observe_contributor_point(double clean,
                                                  double wing,
                                                  double years,
                                                  std::optional<double> previous,
                                                  const contributor_noise_profile& profile,
                                                  math::rng_stream& stream) {
    std::uniform_real_distribution<double> uniform(0.0, 1.0);
    // Every draw is taken before any outcome is read, and the shock is the inverse of one uniform
    // rather than a rejection sampler's, so each call reads the stream the same number of times.
    const double missing = uniform(stream);
    const double stale = uniform(stream);
    const double outlier = uniform(stream);
    const double outlier_side = uniform(stream);
    const double shock = math::normal_quantile(
        std::clamp(uniform(stream), std::numeric_limits<double>::min(), 1.0 - 1e-16));

    if (missing < profile.missing_probability)
        return {};
    if (previous && stale < profile.stale_probability)
        return {.value = previous, .stale = true};

    const double scale = profile.noise * (1.0 + profile.wing_widening * wing) *
                         (1.0 + profile.expiry_widening * std::max(0.0, years - 1.0));
    double value = clean + profile.bias + scale * shock;
    if (outlier < profile.outlier_probability)
        value += outlier_side < 0.5 ? -profile.outlier_size : profile.outlier_size;
    if (profile.quote_step > 0.0)
        value = std::round(value / profile.quote_step) * profile.quote_step;
    return {.value = value};
}

}
