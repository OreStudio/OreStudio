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
#ifndef ORES_ANALYTICS_QUANT_SERVICE_LATENT_SURFACE_GENERATOR_HPP
#define ORES_ANALYTICS_QUANT_SERVICE_LATENT_SURFACE_GENERATOR_HPP

#include "ores.analytics.quant/export.hpp"
#include "ores.analytics.quant/math/rng_stream.hpp"
#include "ores.analytics.quant/service/essvi_surface.hpp"
#include <Eigen/Cholesky>
#include <Eigen/Core>
#include <cstddef>
#include <expected>
#include <optional>
#include <span>
#include <string>
#include <vector>

namespace ores::analytics::quant::service {

/**
 * @brief How the state of a latent volatility surface moves.
 *
 * The state is the forward variance of each segment between quoted expiries, each a level
 * times a square-root deviation that reverts to one, and two Ornstein-Uhlenbeck drivers shared by
 * every expiry, reverting to zero: each expiry's skew is the hyperbolic tangent of its target's
 * inverse plus the first, and its curvature its target times the exponential of the second. The
 * levels and targets move with follow. See the option vol surfaces section of the synthetic
 * market data generation approach.
 */
struct latent_surface_dynamics final {
    /// One for each segment, in expiry order: the reversion speed of its forward variance.
    std::vector<double> variance_reversion;
    /// One for each segment: the volatility of its forward variance.
    std::vector<double> variance_volatility;
    double skew_reversion = 0.0;
    double skew_volatility = 0.0;
    double curvature_reversion = 0.0;
    double curvature_volatility = 0.0;
    /**
     * @brief The correlation of the shocks: the underlying's first, then each segment's forward
     * variance in expiry order, then the skew driver, then the curvature driver.
     */
    Eigen::MatrixXd correlation;
};

/**
 * @brief A latent volatility surface: an eSSVI surface whose slices evolve.
 *
 * Each expiry has a slice of its own, its ATM total variance theta, skew rho and curvature psi.
 * On a ladder of one underlying the variance of each span between two expiries moves, so theta
 * rises with the expiry, and every published surface is held by hold_essvi_surface, free of
 * butterfly and calendar arbitrage however far the drivers and the targets move. On a ladder of
 * own underlyings, as a swaption tenor's, each expiry's variance to it moves on its own, theta
 * need not rise, and each slice is held free of butterfly arbitrage alone.
 *
 * The forward variances step by Euler with a floor, because their shocks must be correlated with
 * the underlying's and the exact transition draws its own. The Feller condition is not enforced,
 * and a long step biases the variance paths toward the floor.
 */
class ORES_ANALYTICS_QUANT_EXPORT latent_surface_generator final {
public:
    /**
     * @brief Starts at a surface, whose slices are the levels and the targets until follow moves
     * them.
     *
     * Refuses a start whose ATM total variance does not rise strictly with the expiry on a
     * ladder of one underlying, or is not positive on a ladder of own underlyings, a skew
     * outside (-1, 1) or a curvature that is not positive and finite, dynamics that do not name
     * one value for each segment, a
     * correlation that is not a positive definite matrix of the right size with a unit diagonal,
     * a reversion, volatility or correlation that is not a finite number, and a step that is not
     * positive.
     *
     * @param dt The year fraction one step represents.
     */
    [[nodiscard]] static std::expected<latent_surface_generator, std::string>
    make(const essvi_surface& start, latent_surface_dynamics dynamics, double dt);

    /// The number of independent standard normals each step reads besides the underlying's.
    [[nodiscard]] std::size_t factor_count() const noexcept;

    /**
     * @brief Advances the state one step.
     *
     * The generator correlates the shocks itself through the dynamics' matrix. A caller that has
     * already correlated them, as the latent market does when it hands each driver its own
     * standard normal, passes the identity for that matrix: the normals then arrive correlated
     * and the root leaves them as they came.
     *
     * @param underlying_shock The standard normal the underlying's own step drew, so the surface
     * moves with its underlying by the correlation.
     * @param independent One independent standard normal for each factor; see factor_count.
     * @throws std::invalid_argument when independent does not hold factor_count normals.
     */
    const essvi_surface& step(double underlying_shock, std::span<const double> independent);

    /// Advances the state one step, drawing its independent normals from the stream.
    const essvi_surface& step(double underlying_shock, math::rng_stream& stream);

    /**
     * @brief Moves the levels and the shape targets to the surface the underlying's law gives
     * now, one slice per expiry.
     *
     * Each forward variance is its level times the surface's own deviation, which reverts to one
     * at the segment's reversion speed, and each expiry's skew and curvature are its targets moved
     * by the two shared drivers. A surface that follows its underlying moves both to what the
     * underlying's state gives now, so it moves with the underlying on the same step, in level and
     * in shape, and keeps its own noise around both. The surface is republished.
     *
     * Refuses a list that does not hold one slice for each expiry, ATM total variances that do not
     * rise strictly from zero on a ladder of one underlying or are not positive on a ladder of own
     * underlyings, a skew outside (-1, 1) and a curvature that is not positive and finite.
     */
    [[nodiscard]] std::expected<void, std::string> follow(std::span<const essvi_slice> law);

    /// The surface the state gives now.
    [[nodiscard]] const essvi_surface& surface() const noexcept;

private:
    latent_surface_generator() = default;
    /// Sets the levels and the shape targets from one slice per expiry.
    void set_law(std::span<const essvi_slice> law);
    void publish();

    latent_surface_dynamics dynamics_;
    Eigen::MatrixXd root_;
    double dt_ = 0.0;
    /// Each expiry's span from the expiry before it, or from now on a ladder of own underlyings.
    std::vector<double> segment_years_;
    /// Each span's variance is its level times its deviation, which reverts to one.
    std::vector<double> variance_levels_;
    std::vector<double> deviations_;
    /// Each expiry's skew and curvature before the drivers move them.
    std::vector<double> skew_targets_;
    std::vector<double> curvature_targets_;
    double skew_driver_ = 0.0;
    double curvature_driver_ = 0.0;
    essvi_surface surface_;
};

/**
 * @brief How a synthetic contributor's quotes differ from the clean ones.
 *
 * A profile with every field zero is the clean contributor, whose quotes are the truth.
 */
struct contributor_noise_profile final {
    /// The standard deviation of the measurement noise at an ATM point of one year, in volatility.
    double noise = 0.0;
    /// How much larger the noise is on a wing: a factor of (1 + wing_widening * wing), where a
    /// point's wing is its distance from ATM in [0, 0.5].
    double wing_widening = 0.0;
    /// How much larger the noise is for each year past one.
    double expiry_widening = 0.0;
    /// The step the contributor rounds its quotes to; zero for none.
    double quote_step = 0.0;
    /// The chance a point is not published this step.
    double missing_probability = 0.0;
    /// The chance a point repeats the contributor's last value for it.
    double stale_probability = 0.0;
    /// The chance a point is off by outlier_size, in either direction.
    double outlier_probability = 0.0;
    double outlier_size = 0.0;
    /// A persistent offset of every point, in volatility.
    double bias = 0.0;
};

/**
 * @brief Why a noise profile cannot be applied, or nothing when it can.
 *
 * Refuses a probability outside [0, 1] and a negative noise, widening, quote step or outlier size.
 */
[[nodiscard]] ORES_ANALYTICS_QUANT_EXPORT std::optional<std::string>
contributor_noise_profile_error(const contributor_noise_profile& profile);

/// What a contributor publishes for one point.
struct contributor_observation final {
    /// Empty when the contributor publishes nothing for the point this step.
    std::optional<double> value;
    bool stale = false;
};

/**
 * @brief One contributor's observation of one clean point.
 *
 * Each call draws the same number of values from the stream, whatever the profile and the
 * outcome, so a change to one field of a profile does not move a later point's draws. A noisy
 * value is not clamped: a contributor can publish a volatility a desk would discard.
 *
 * @param wing How far the point sits from ATM, in [0, 0.5]: zero at ATM, and 0.5 minus the
 * delta of a point quoted by delta.
 * @param years The point's expiry.
 * @param previous The value the contributor last published for the point, which a stale point
 * repeats unchanged.
 * @param profile A profile contributor_noise_profile_error accepts.
 */
[[nodiscard]] ORES_ANALYTICS_QUANT_EXPORT contributor_observation
observe_contributor_point(double clean,
                          double wing,
                          double years,
                          std::optional<double> previous,
                          const contributor_noise_profile& profile,
                          math::rng_stream& stream);

}

#endif
