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

namespace ores::analytics::quant::domain {

/// The trading days in a year, by which a daily variance is annualised.
inline constexpr double volatility_days_per_year = 252.0;

/**
 * @brief The physical volatility state of a process: where its variance is, and where it goes.
 *
 * The variances and the reversion are annual and in the units of the process's own moves: the
 * variance of a log return for a price, and of an absolute change for a rate. A reader
 * forecasts the variance to a horizon from those three, and the shape of a return over the
 * horizon from a day's shape, which is what a latent surface struck against the process reads
 * to start and to follow it.
 */
struct volatility_state final {
    /// The instantaneous variance now.
    double variance = 0.0;
    /// The variance the state reverts to.
    double long_run_variance = 0.0;
    /// The speed it reverts at, a year's rate; zero when the variance does not move.
    double reversion = 0.0;
    /// The skewness of a day's return; zero for a normal one. A process that leaves the shape
    /// unset states a normal return, and a surface started from it has a flat smile.
    double skewness = 0.0;
    /// The excess kurtosis of a day's return; zero for a normal one.
    double excess_kurtosis = 0.0;
    /// The speed the underlying's own level reverts at, a year's rate: the mean reversion of a
    /// short rate, which carries its volatility to a swaption's; zero for a spot, whose level
    /// does not revert.
    double level_reversion = 0.0;

    bool operator==(const volatility_state&) const = default;
};

}

#endif
