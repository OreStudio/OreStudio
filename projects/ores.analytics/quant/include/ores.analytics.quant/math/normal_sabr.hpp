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
#ifndef ORES_ANALYTICS_QUANT_MATH_NORMAL_SABR_HPP
#define ORES_ANALYTICS_QUANT_MATH_NORMAL_SABR_HPP

#include "ores.analytics.quant/export.hpp"
#include <expected>
#include <span>
#include <string>
#include <vector>

namespace ores::analytics::quant::math {

/**
 * @file normal_sabr.hpp
 * @brief A swaption smile placed on a derived level: normal SABR, and the checks a cube must pass.
 *
 * The smile is SABR with beta = 0 in the parameterisation of Hagan, Kumar, Lesniewski and Woodward
 * (2002), whose implied normal volatility is closed form. Only the level at the money is measured;
 * the skew rho and the volatility of volatility nu are authored. The strike is a standardised
 * distance d from the forward, in units of the ATM volatility times the root of the expiry, which
 * is the axis the derived quotes and the calibration share, so the smile reads the same d whatever
 * the level.
 *
 * The closed form can admit a negative density in a far wing. Rather than correct it, every smile
 * placed here is checked for a negative density across its ladder, and a smile that fails is
 * refused with the reason. A pair of expiries whose total variance falls at one money strike is
 * refused the same way. The co-terminal relation of Johnson and Nonas (2009) is measured, not
 * enforced: it is a residual to report.
 */

/// The authored part of a normal SABR smile: everything but the level, which is measured.
struct normal_sabr_shape final {
    /// The correlation of the forward and its volatility, in (-1, 1): the skew.
    double rho = 0.0;
    /// The volatility of the volatility, per root year: how fast the wings leave the money.
    double nu = 0.0;
};

/**
 * @brief The normal volatility the smile states at the standardised distance @p distance.
 *
 * The smile's alpha is pinned so that the volatility at the money is @p atm exactly, which keeps
 * the measured level the one number the smile does not move. With that pin the volatility at a
 * distance is atm * zeta / x(zeta), where zeta = -nu d sqrt(T) (1 + (2 - 3 rho^2) nu^2 T / 24).
 *
 * @pre @p atm and @p expiry_years are positive, nu is not negative and rho lies in (-1, 1).
 */
[[nodiscard]] ORES_ANALYTICS_QUANT_EXPORT double
normal_sabr_vol(double atm, double expiry_years, normal_sabr_shape shape, double distance) noexcept;

/**
 * @brief The smile at each distance of @p ladder, or why it has none.
 *
 * Refused for a level or an expiry that is not positive, for a shape outside its domain, and for a
 * smile whose density is negative somewhere between the ladder's lowest and highest distance: the
 * call price is read on a fine grid across that span and its second difference must not fall below
 * zero. The refusal names the distance where the density first goes negative.
 */
[[nodiscard]] ORES_ANALYTICS_QUANT_EXPORT std::expected<std::vector<double>, std::string>
place_normal_sabr(double atm,
                  double expiry_years,
                  normal_sabr_shape shape,
                  std::span<const double> ladder);

/// One expiry's smile of a term, as the calendar check reads it.
struct sabr_expiry final {
    double expiry_years;
    double atm;
};

/**
 * @brief Why a later expiry's total variance falls below an earlier one's at a money strike, or
 * an empty text when it does not.
 *
 * Both smiles share @p shape. For each distance of @p ladder at the earlier expiry, the money
 * strike it names is read at the later expiry at the distance that strike is there, and the later
 * total variance must not be below the earlier.
 */
[[nodiscard]] ORES_ANALYTICS_QUANT_EXPORT std::string
calendar_breach(sabr_expiry earlier,
                sabr_expiry later,
                normal_sabr_shape shape,
                std::span<const double> ladder);

/**
 * @brief How far a co-terminal triple breaks the triangle of Johnson and Nonas (2009), or zero.
 *
 * A swap of term a + b from an expiry is, to first order, a swap of term a from that expiry and a
 * swap of term b from the expiry plus a, each weighted by its share of the annuity, taken here as
 * its share of the term. The long swap's normal volatility must then lie between the difference
 * and the sum of the two weighted volatilities. The shorter swaps are read at their own expiries,
 * so the residual is a diagnostic rather than a bound: the second swap's volatility is quoted to
 * a later expiry than the triple's.
 *
 * @pre The terms are positive.
 */
[[nodiscard]] ORES_ANALYTICS_QUANT_EXPORT double co_terminal_residual(double long_vol,
                                                                      double first_vol,
                                                                      double first_term,
                                                                      double second_vol,
                                                                      double second_term) noexcept;

}

#endif
