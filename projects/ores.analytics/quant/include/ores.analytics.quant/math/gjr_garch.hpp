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
#ifndef ORES_ANALYTICS_QUANT_MATH_GJR_GARCH_HPP
#define ORES_ANALYTICS_QUANT_MATH_GJR_GARCH_HPP

#include "ores.analytics.quant/export.hpp"
#include "ores.analytics.quant/math/mixture_tilt.hpp"
#include "ores.analytics.quant/math/return_moments.hpp"
#include <expected>
#include <optional>
#include <span>
#include <string>
#include <vector>

namespace ores::analytics::quant::math {

/**
 * @brief The reaction and carry-over of a GJR-GARCH(1,1) variance.
 *
 * sigma2(t+1) = omega + (alpha + gamma * 1{shock(t) < 0}) * shock(t)^2 + beta * sigma2(t),
 * after Glosten, Jagannathan and Runkle (1993). gamma may be negative: in FX the
 * direction that raises volatility depends on how the pair is quoted.
 */
struct gjr_garch_shape final {
    double alpha = 0.0;
    double gamma = 0.0;
    double beta = 0.0;

    friend bool operator==(const gjr_garch_shape&, const gjr_garch_shape&) = default;
};

/**
 * @brief The long-run component of Engle and Lee (1999), which a short-run variance reverts to.
 *
 * The level q moves as q(t+1) = L + rho (q(t) - L) + phi (shock(t)^2 - sigma2(t)): it reverts
 * to the long-run variance L at the persistence rho, slower than the short-run variance does,
 * and reacts to the day's surprise in the squared shock by phi.
 */
struct long_run_component final {
    /// rho, the persistence of the level per day.
    double persistence = 0.0;
    /// phi, the level's reaction to a day's surprise.
    double reaction = 0.0;

    friend bool operator==(const long_run_component&, const long_run_component&) = default;
};

/// A component GARCH's state on a day: the variance, and the level it reverts to.
struct garch_variance final {
    double variance = 0.0;
    /// The long-run component's level; the long-run variance when the model has none.
    double level = 0.0;

    friend bool operator==(const garch_variance&, const garch_variance&) = default;
};

/**
 * @brief A GJR-GARCH(1,1) variance in its admissible region.
 *
 * Built only by make(), so a model in hand always has a positive variance and a
 * finite long-run level. The long-run variance is a parameter and omega follows from
 * it, which is variance targeting (Engle and Mezrich, 1996).
 */
class ORES_ANALYTICS_QUANT_EXPORT gjr_garch_model final {
public:
    /**
     * @brief The model, or why it is outside the admissible region.
     *
     * Refuses alpha < 0, beta < 0, alpha + gamma < 0, a persistence of one or more,
     * a long-run variance that is not positive and finite, and a p_minus outside [0, 1]; and,
     * for a long-run component, a reaction below zero or a persistence that is not above the
     * short-run persistence and below one, so the level is the slower of the two.
     *
     * @param p_minus E[z^2 1{z < 0}] of the standardised shock, one half when it is symmetric.
     */
    static std::expected<gjr_garch_model, std::string>
    make(const gjr_garch_shape& shape,
         double long_run_variance,
         double p_minus,
         std::optional<long_run_component> long_run = std::nullopt);

    /**
     * @brief Whether make() accepts this shape and p_minus, given a positive, finite
     * long-run variance, without building the reason it would refuse.
     *
     * A fit asks this at every point its simplex visits, so it allocates nothing.
     */
    static bool admissible(const gjr_garch_shape& shape,
                           double p_minus,
                           std::optional<long_run_component> long_run = std::nullopt) noexcept;

    const gjr_garch_shape& shape() const noexcept {
        return shape_;
    }
    double long_run_variance() const noexcept {
        return long_run_variance_;
    }
    double p_minus() const noexcept {
        return p_minus_;
    }
    /// The long-run component, when the model is a component GARCH.
    const std::optional<long_run_component>& long_run() const noexcept {
        return long_run_;
    }
    /// alpha + beta + gamma * p_minus, below one: the short-run variance's persistence.
    double persistence() const noexcept {
        return shape_.alpha + shape_.beta + shape_.gamma * p_minus_;
    }
    double omega() const noexcept {
        return omega_;
    }

    /**
     * @brief The state after a shock: the recursion.
     *
     * With no long-run component the level stays at the long-run variance and the variance is
     * omega + (alpha + gamma 1{shock < 0}) shock^2 + beta sigma2. With one, the deviation of
     * the variance from the level reverts at the persistence, k = alpha + gamma p_minus:
     * sigma2(t+1) - q(t+1) = (k + beta)(sigma2 - q) + (alpha + gamma 1{shock < 0}) shock^2 -
     * k sigma2, Engle and Lee's form with the asymmetry of Glosten, Jagannathan and Runkle.
     * The level and the variance are held above a ten-thousandth of the long-run variance, as
     * a component GARCH has no bound of its own that keeps them positive.
     */
    garch_variance next(const garch_variance& state, double shock) const noexcept;

    friend bool operator==(const gjr_garch_model&, const gjr_garch_model&) = default;

private:
    gjr_garch_model(const gjr_garch_shape& shape,
                    double long_run_variance,
                    double p_minus,
                    std::optional<long_run_component> long_run);

    gjr_garch_shape shape_;
    std::optional<long_run_component> long_run_;
    double long_run_variance_;
    double p_minus_;
    double omega_;
};

/**
 * @brief The states a model gives a series of shocks, the level starting at the long-run
 * variance.
 *
 * Element 0 is the initial state, and element t + 1 the state after shock t,
 * so the result is one longer than the shocks and its last element is the forecast.
 */
ORES_ANALYTICS_QUANT_EXPORT std::vector<garch_variance>
filter(const gjr_garch_model& model, std::span<const double> shocks, double initial_variance);

/**
 * @brief The Gaussian quasi-likelihood cost of a series under a model.
 *
 * The mean over t of (log sigma2(t) + shock(t)^2 / sigma2(t)) / 2, with sigma2(0) the
 * initial variance: the negative log-likelihood per observation without its constant,
 * the cost QuantLib's Garch11 minimises. Infinite when a variance is not positive.
 */
ORES_ANALYTICS_QUANT_EXPORT double
mean_cost(const gjr_garch_model& model, std::span<const double> shocks, double initial_variance);

/// The mean and the variance of a mixture.
struct mixture_moments final {
    double mean;
    double variance;
};

ORES_ANALYTICS_QUANT_EXPORT mixture_moments moments_of(const mixture& m);

/**
 * @brief The skewness and excess kurtosis of a mixture of normals.
 *
 * A component with mean mu and stdev s, a distance d = mu - m from the mixture's mean m,
 * contributes d^3 + 3 d s^2 to the third central moment and d^4 + 6 d^2 s^2 + 3 s^4 to the
 * fourth. A mixture with no variance has no shape.
 */
ORES_ANALYTICS_QUANT_EXPORT return_shape shape_of(const mixture& m);

/**
 * @brief The excess kurtosis of a day's return under a GJR-GARCH variance, over all days.
 *
 * A day's return is its variance times a shock of kurtosis K. Its variance moves from day to day,
 * so the return's kurtosis over all days exceeds K: it is K (1 - P^2) / (1 - m), with P the
 * persistence and m = beta^2 + 2 beta (alpha + p gamma) + K (alpha^2 + p (2 alpha gamma +
 * gamma^2)), for p the probability of a negative shock (He and Terasvirta, 1999, Journal of
 * Econometrics 92(1); Ling and McAleer, 2002, Journal of Econometrics 106(1)). The fourth
 * moment of a shock below zero is taken as p K, exact for a symmetric shock. Infinite when m is
 * one or more, where the fourth moment does not exist.
 *
 * @param shock_kurtosis The kurtosis of a day's shock, three for a normal one.
 */
ORES_ANALYTICS_QUANT_EXPORT double unconditional_excess_kurtosis(const gjr_garch_model& model,
                                                                 double shock_kurtosis) noexcept;

/// How a GJR-GARCH variance moves in its diffusion limit, per day.
struct gjr_garch_variance_motion final {
    /// The standard deviation of the relative change of the variance over a day.
    double volatility_of_variance = 0.0;
    /// The correlation of the day's shock with the change of the variance.
    double correlation = 0.0;
};

/**
 * @brief The volatility of a GJR-GARCH variance and its correlation with the shock, per day.
 *
 * The variance moves by h (u - E[u]) for u = (alpha + gamma 1{z < 0}) z^2, so its relative
 * change has the standard deviation of u, and the shock z correlates with it by
 * (alpha E[z^3] + gamma E[z^3 1{z < 0}]) / sd(u), which is the diffusion limit of Nelson (1990,
 * Journal of Econometrics 45) with the asymmetry of Glosten, Jagannathan and Runkle (1993). A
 * normal shock and no asymmetry give sqrt(2) alpha and zero; an asymmetry makes the
 * correlation negative. The moments of a shock below zero are those of the shock's first
 * Edgeworth terms, E[z^3 1{z < 0}] = skew / 2 - sqrt(2 / pi) and E[z^4 1{z < 0}] = 3 / 2 -
 * 2 skew sqrt(2 / pi) + excess kurtosis / 2, which are exact for a normal shock. The same
 * expansion gives E[z^2 1{z < 0}] = 1/2 - skew / (3 sqrt(2 pi)), which is
 * daily_negative_second_moment's, so the model's p_minus and these moments read one shock.
 *
 * @param shock_shape The skewness and excess kurtosis of a day's standardised shock.
 */
ORES_ANALYTICS_QUANT_EXPORT gjr_garch_variance_motion
variance_motion(const gjr_garch_model& model, const return_shape& shock_shape) noexcept;

/// How the two components of a component GARCH move in their diffusion limit, per day.
struct component_garch_motion final {
    /// The short-run deviation's motion: variance_motion's.
    gjr_garch_variance_motion short_run;
    /// The level's motion, phi sd(z^2), and its correlation with the shock, skew / sd(z^2).
    gjr_garch_variance_motion long_run;
    /// The correlation of the two components' changes, both driven by the day's shock.
    double correlation = 0.0;
};

/**
 * @brief The motion of each component of a component GARCH relative to the variance, per day.
 *
 * The deviation moves by sigma2 (u - k) for u = (alpha + gamma 1{z < 0}) z^2 and the level by
 * sigma2 phi (z^2 - 1), so the two correlate by (alpha E[z^4] + gamma E[z^4 1{z < 0}] - k) /
 * (sd(u) sd(z^2)), with the moments of variance_motion. A model with no long-run component
 * has a long-run motion of zero.
 */
ORES_ANALYTICS_QUANT_EXPORT component_garch_motion
component_motion(const gjr_garch_model& model, const return_shape& shock_shape) noexcept;

/**
 * @brief E[z^2 1{z < 0}] of the mixture standardised to mean zero and variance one.
 *
 * Each component contributes the second moment of its normal truncated at zero,
 * (mu^2 + s^2) Phi(-mu / s) - mu s phi(mu / s), with mu and s its standardised mean
 * and stdev. One half for any symmetric mixture.
 */
ORES_ANALYTICS_QUANT_EXPORT double negative_second_moment(const mixture& m);

/**
 * @brief E[z^2 1{z < 0}] of a day's shock, the standardised sum of ticks_per_day
 * independent draws of the mixture.
 *
 * A GJR-GARCH carried from day to day reacts to the day's shock, not to one tick's,
 * and summing draws thins the mixture's skew as one over the square root of their
 * count. The value follows the first Edgeworth term of the sum,
 * 1/2 - skew / (3 sqrt(2 pi) sqrt(ticks_per_day)), held to [0, 1]. A day of one tick
 * or fewer is one draw, so it takes negative_second_moment exactly.
 */
ORES_ANALYTICS_QUANT_EXPORT double daily_negative_second_moment(const mixture& m,
                                                                double ticks_per_day);

/// The starts a fit begins from, when the caller names none.
ORES_ANALYTICS_QUANT_EXPORT std::vector<gjr_garch_shape> default_fit_starts();

/// A start of a component fit: the short-run shape and the long-run component.
struct component_fit_start final {
    gjr_garch_shape shape;
    long_run_component long_run;
};

/// The starts a component fit begins from.
ORES_ANALYTICS_QUANT_EXPORT std::vector<component_fit_start> default_component_fit_starts();

/// Two starts agree when their costs differ by no more than this, per observation.
inline constexpr double fit_starts_agreement = 1e-6;

/// The model that fits a series best, with its cost and how the search ended.
struct gjr_garch_fit final {
    gjr_garch_model model;
    double cost;
    /// How many of the starts converged; the best is taken over all of them.
    int starts_converged;
    /// How many starts the search ran from.
    int starts_tried = 0;
    /**
     * True when every start that reached an admissible point reached the best cost, within
     * fit_starts_agreement. Starts that end in different basins say the optimum is not well
     * identified, which a reviewer should see before trusting the shape.
     */
    bool starts_agreed = false;
};

/**
 * @brief Fit a GJR-GARCH(1,1) to a series of returns by quasi maximum likelihood.
 *
 * The returns are demeaned, the long-run variance is their sample variance, and the
 * shape minimises mean_cost() from each start by the simplex method, the variance
 * filtered from the long-run level. The best of the starts is kept, so a start in a
 * poor basin does not decide the result. A Gaussian likelihood is consistent for the
 * shape even when the true shock is not normal, provided the mean and the variance
 * are right (Bollerslev and Wooldridge, 1992). Refuses fewer than three returns, a
 * series with no variance, and a fit that reaches no admissible point.
 */
ORES_ANALYTICS_QUANT_EXPORT std::expected<gjr_garch_fit, std::string> fit_gjr_garch(
    std::span<const double> returns, double p_minus, std::span<const gjr_garch_shape> starts);

ORES_ANALYTICS_QUANT_EXPORT std::expected<gjr_garch_fit, std::string>
fit_gjr_garch(std::span<const double> returns, double p_minus);

/**
 * @brief The component GARCH that fits a series best, by the Gaussian quasi-likelihood.
 *
 * The long-run variance is the sample variance, as in fit_gjr_garch, and the search runs over
 * alpha, gamma, beta, rho and phi, held to the region make() accepts. A slow component is
 * identified only from a window several times its reversion time, which the caller judges.
 */
ORES_ANALYTICS_QUANT_EXPORT std::expected<gjr_garch_fit, std::string> fit_component_garch(
    std::span<const double> returns, double p_minus, std::span<const component_fit_start> starts);

/// The component fit from default_component_fit_starts().
ORES_ANALYTICS_QUANT_EXPORT std::expected<gjr_garch_fit, std::string>
fit_component_garch(std::span<const double> returns, double p_minus);

}

#endif
