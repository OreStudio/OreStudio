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
#ifndef ORES_ANALYTICS_QUANT_DOMAIN_VOLATILITY_STATE_HPP
#define ORES_ANALYTICS_QUANT_DOMAIN_VOLATILITY_STATE_HPP

#include <array>
#include <cstddef>
#include <span>

namespace ores::analytics::quant::domain {

/// The trading days in a year, by which a daily variance is annualised.
inline constexpr double volatility_days_per_year = 252.0;

/**
 * @brief One component of an underlying's variance and the dynamics it moves by.
 *
 * Every number is annual. The volatility of variance is that of the factor's change relative
 * to the underlying's whole variance, so a state of one lognormal factor states the volatility
 * of its log and a factor whose variance does not move states zero. A component that is a
 * deviation from another, the short-run component of Engle and Lee (1999), reverts to zero
 * and may be below it; the volatility is still defined, where a log is not. The correlation
 * is of the underlying's shock with the factor's, which is what gives a smile its skew.
 *
 * The factor states only the motion its variance has beyond the state's backbone. A variance
 * that moves only because the underlying's level does, as a square-root or a lognormal rate's
 * does, states no motion of its own: the backbone already gives the smile that motion's skew,
 * and a factor stating it too would give the skew twice.
 */
struct variance_factor final {
    /// The variance the factor contributes now; below zero for a deviation under its mean, so it
    /// is not a variance on its own: only the state's sum of its factors is.
    double variance = 0.0;
    /// The variance the factor reverts to, not negative.
    double long_run_variance = 0.0;
    /// The speed it reverts at; zero when the variance does not revert.
    double reversion = 0.0;
    /// The volatility of the factor's change over the underlying's whole variance; zero when
    /// the factor does not move.
    double volatility_of_variance = 0.0;
    /// The correlation of the underlying's shock with the factor's, in [-1, 1].
    double correlation = 0.0;

    bool operator==(const variance_factor&) const = default;
};

/// The most variance factors a state carries: a short-run and a long-run component.
inline constexpr std::size_t most_variance_factors = 2;

/**
 * @brief The physical volatility state of a process: the dynamics a smile is read from.
 *
 * The underlying's variance is the sum of its factors, in the units of the process's own
 * moves: the variance of a log return for a price, and of an absolute change for a rate.
 * Beside the factors the state carries what they do not: the backbone, the shape of the part
 * of a day's return that is independent from day to day, and the reversion of the
 * underlying's own level. A latent surface struck against the process reads it to start and
 * to follow it.
 */
struct volatility_state final {
    /// The factors, of which the first factor_count are the state's.
    std::array<variance_factor, most_variance_factors> factors{};
    /// How many factors the state carries, at most most_variance_factors.
    std::size_t factor_count = 0;
    /// The correlation of the first factor's shock with the second's, in [-1, 1]: one when
    /// both move on the same shock, as the components of a component GARCH do. Unused with one
    /// factor.
    double factor_correlation = 0.0;
    /// The power of the underlying's level its volatility scales with: zero for a normal
    /// short rate, one half for a square-root one, one for a lognormal rate or a price.
    double backbone = 1.0;
    /// The skewness of the independent part of a day's return; zero for a normal one.
    double skewness = 0.0;
    /// The excess kurtosis of the independent part of a day's return; zero for a normal one.
    double excess_kurtosis = 0.0;
    /// The speed the underlying's own level reverts at, a year's rate: the mean reversion of a
    /// short rate, which carries its volatility to a swaption's; zero for a spot, whose level
    /// does not revert.
    double level_reversion = 0.0;

    /// The state's factors.
    [[nodiscard]] std::span<const variance_factor> active() const noexcept {
        return {factors.data(), factor_count < factors.size() ? factor_count : factors.size()};
    }

    /// The underlying's variance now: the sum of its factors'.
    [[nodiscard]] double variance() const noexcept {
        double sum = 0.0;
        for (const auto& f : active())
            sum += f.variance;
        return sum;
    }

    /// The variance the underlying reverts to: the sum of its factors' long-run variances.
    [[nodiscard]] double long_run_variance() const noexcept {
        double sum = 0.0;
        for (const auto& f : active())
            sum += f.long_run_variance;
        return sum;
    }

    bool operator==(const volatility_state&) const = default;
};

}

#endif
