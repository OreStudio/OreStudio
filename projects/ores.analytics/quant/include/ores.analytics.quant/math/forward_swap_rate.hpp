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
#ifndef ORES_ANALYTICS_QUANT_MATH_FORWARD_SWAP_RATE_HPP
#define ORES_ANALYTICS_QUANT_MATH_FORWARD_SWAP_RATE_HPP

#include "ores.analytics.quant/export.hpp"
#include "ores.analytics.quant/math/fx_pair_market.hpp"
#include <chrono>
#include <expected>
#include <span>
#include <string>

namespace ores::analytics::quant::math {

/**
 * @brief The par rate of a swap that starts at an option's expiry, from one currency's curve.
 *
 * The swap starts @p expiry_years after the spot date and runs @p term_years. Its fixed leg pays
 * once a year, the last payment at the swap's end, each accruing the days since the one before
 * over 365; a date is the spot date plus the years in days of 365.25, rounded. The rate is the
 * discount at the start less the discount at the end, over the annuity of the fixed leg, which is
 * the forward a swaption on the swap is struck against. A single-curve rate: the curve both
 * projects and discounts.
 *
 * A date past the curve's last point holds the curve flat, as a term structure is held beyond its
 * end: the continuously compounded zero rate at the last point applies to it, so a swap that
 * outlasts the curve is priced without extrapolating the curve's slope. The last point is the
 * curve's latest, as discount_factor_at requires the points in date order.
 *
 * Refuses an expiry below zero, a term not above zero, either not finite, what
 * discount_factor_at refuses of the curve at any date within it, and a curve whose last point is
 * the spot date, which states no rate to hold.
 *
 * @param curve The currency's curve, as the run's board holds it.
 */
[[nodiscard]] ORES_ANALYTICS_QUANT_EXPORT std::expected<double, std::string>
forward_swap_rate(std::span<const fx_curve_point> curve,
                  std::chrono::year_month_day spot_date,
                  double expiry_years,
                  double term_years);

}

#endif
