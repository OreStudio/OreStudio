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
#ifndef ORES_ANALYTICS_QUANT_MATH_CAP_STRIP_HPP
#define ORES_ANALYTICS_QUANT_MATH_CAP_STRIP_HPP

#include "ores.analytics.quant/export.hpp"
#include "ores.analytics.quant/math/fx_pair_market.hpp"
#include <chrono>
#include <cstddef>
#include <expected>
#include <span>
#include <string>

namespace ores::analytics::quant::math {

/**
 * @brief One caplet of a cap: when its rate fixes, the forward rate it fixes on, and the value
 * today of one unit of rate it pays.
 */
struct caplet_period final {
    /// When the caplet's variance stops building: a term rate's fixing, or a compounded
    /// overnight rate's start plus a third of its accrual.
    double fixing_years = 0.0;
    double forward = 0.0;
    /// The period's accrual times the discount factor at its payment.
    double weight = 0.0;
};

/**
 * @brief How a caplet's rate is set, which decides the periods a cap holds and when each
 * caplet's variance stops building.
 */
enum class caplet_rate {
    /// A term rate, such as a LIBOR: it fixes at its period's start, so the first period's rate is
    /// known today and a cap leaves it out, and a caplet's variance stops at its fixing.
    term,
    /// A rate compounded from the overnight fixings of its whole period: nothing of the first
    /// period is known today, so a cap holds it, and a caplet's variance builds through its
    /// period, to its start plus a third of its accrual (Lyashenko and Mercurio 2019, section 6.3),
    /// as ORE's overnight caplet pricer reads it.
    compounded_overnight
};

/**
 * @brief How many caplets a cap of @p maturity_years holds on an index of @p index_years.
 *
 * A cap covers the periods of its index from the spot date to its maturity: a term rate's cap
 * leaves out the first, whose rate is already known, so a 1Y cap on a 3M index holds three
 * caplets; a compounded overnight cap holds all four. A maturity that is not a whole number of
 * periods is rounded to the nearest.
 */
[[nodiscard]] ORES_ANALYTICS_QUANT_EXPORT std::size_t
caplet_count(double maturity_years, double index_years, caplet_rate rate) noexcept;

/**
 * @brief The caplets of a cap, from one currency's curve.
 *
 * A term rate's caplet i covers [i delta, (i + 1) delta] after the spot date, for i from one to
 * caplet_count, and fixes at its start; a compounded overnight caplet i covers the same period for
 * i from zero, and its variance stops at its start plus a third of delta. Each date is the spot
 * date plus the years in days of 365.25, rounded. Its forward is the simple
 * rate between the two discount factors, accruing the days between them over 365; its weight is
 * that accrual times the discount factor at the period's end. A single-curve strip: the curve
 * both projects and discounts, as forward_swap_rate reads it, and is held flat past its end.
 *
 * Refuses an index or a maturity that is not positive and finite, a cap of no caplet, an out
 * span that is not caplet_count long, and what held_discount_factor refuses.
 *
 * @param out Where the caplets are written, one for each, so a caller that reads a strip every
 * tick allocates nothing.
 */
[[nodiscard]] ORES_ANALYTICS_QUANT_EXPORT std::expected<void, std::string>
fill_cap_strip(std::span<const fx_curve_point> curve,
               std::chrono::year_month_day spot_date,
               double maturity_years,
               double index_years,
               caplet_rate rate,
               std::span<caplet_period> out);

/**
 * @brief The ATM strike of a cap: the forward swap rate of its strip, the forwards weighted by
 * their weights, at which the cap and the floor are worth the same.
 *
 * @pre @p strip is not empty and its weights are positive.
 */
[[nodiscard]] ORES_ANALYTICS_QUANT_EXPORT double
cap_atm_strike(std::span<const caplet_period> strip) noexcept;

/**
 * @brief The Bachelier price of a call on a forward @p forward struck at @p strike, whose normal
 * total variance to expiry is @p total_variance, per unit of rate and undiscounted.
 */
[[nodiscard]] ORES_ANALYTICS_QUANT_EXPORT double
bachelier_call(double forward, double strike, double total_variance) noexcept;

/**
 * @brief The time value of a cap struck at @p strike, each caplet at its own normal total
 * variance: its price less what it would pay were every forward to fix where it stands.
 *
 * A caplet and the floorlet of the same strike have the same time value, by parity, so the time
 * value is a floor's as much as a cap's.
 *
 * @pre @p total_variances holds one value for each caplet of @p strip.
 */
[[nodiscard]] ORES_ANALYTICS_QUANT_EXPORT double
cap_time_value(std::span<const caplet_period> strip,
               std::span<const double> total_variances,
               double strike) noexcept;

/**
 * @brief The flat normal volatility of a cap: the one Bachelier volatility that, applied to
 * every caplet, gives the cap's time value with each caplet at its own normal total variance.
 *
 * The flat volatility is what a cap is quoted at. It is solved on the time value rather than the
 * price, which parity makes the floor's too, so one solve serves a cap and a floor and stays
 * well conditioned far from the money.
 *
 * Refuses total variances that are not one for each caplet, a total variance that is negative
 * or not finite, and a time value too small to resolve.
 */
[[nodiscard]] ORES_ANALYTICS_QUANT_EXPORT std::expected<double, std::string>
cap_flat_normal_volatility(std::span<const caplet_period> strip,
                           std::span<const double> total_variances,
                           double strike);

}

#endif
