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
#ifndef ORES_MARKETDATA_SERVICE_APP_IR_VOL_SURFACE_CALIBRATION_FIT_HPP
#define ORES_MARKETDATA_SERVICE_APP_IR_VOL_SURFACE_CALIBRATION_FIT_HPP

#include "ores.marketdata.service/export.hpp"
#include <cstddef>
#include <expected>
#include <map>
#include <optional>
#include <span>
#include <string>
#include <string_view>
#include <vector>

namespace ores::marketdata::service::app {

/**
 * @brief The strike ladder of a blueprint: the labels it lists and the distance each states.
 *
 * A swaption's strike is stated as a standardised distance from the money, in units of the ATM,
 * so the level the blueprint writes -- ATM, +1, -2 -- is the distance the fit works in. The ladder
 * is ordered by distance, lowest first, because that is the order the surface's points are
 * written in and the order a wing check walks.
 */
struct ir_vol_strike_ladder final {
    std::vector<std::string> labels;
    std::vector<double> distances;

    [[nodiscard]] std::size_t size() const noexcept {
        return labels.size();
    }
};

/**
 * @brief The distance a strike level states.
 *
 * The money is zero and a wing is the whole number it names, signed: the ladder is two wings on
 * each side of the money, so =+1= is one standard deviation above it and =-2= two below.
 */
[[nodiscard]] ORES_MARKETDATA_SERVICE_EXPORT std::expected<double, std::string>
strike_distance(std::string_view level);

/**
 * @brief Reads a blueprint's comma-separated strike levels, lowest distance first.
 */
[[nodiscard]] ORES_MARKETDATA_SERVICE_EXPORT std::expected<ir_vol_strike_ladder, std::string>
strike_ladder_from(std::string_view text);

/// The expiries or terms of a blueprint's output grid: the labels it lists and the years each
/// names.
struct ir_vol_tenor_ladder final {
    std::vector<std::string> labels;
    std::vector<double> years;

    [[nodiscard]] std::size_t size() const noexcept {
        return labels.size();
    }
};

/**
 * @brief Reads a blueprint's comma-separated tenors, as @p what names them, shortest first.
 *
 * A label that is no tenor is refused: the time axis of the surface is what the calendar check
 * and the interpolation are stated on, and a grid whose axis is unknown cannot be checked.
 */
[[nodiscard]] ORES_MARKETDATA_SERVICE_EXPORT std::expected<ir_vol_tenor_ladder, std::string>
tenor_ladder_from(std::string_view text, std::string_view what);

/// The quotes of one cell of a surface: the volatility at each distance a contributor quoted.
struct ir_vol_cell_quotes final {
    std::map<double, double> by_distance;
};

/// A cell's smile: the normal volatility at the money and its slope per standardised distance.
struct ir_vol_smile final {
    double at_money = 0.0;
    double skew = 0.0;
};

/// The smile fitted to one cell's quotes, or what the fit could not read.
struct ir_vol_cell_fit final {
    bool fitted = false;
    ir_vol_smile smile;
    /// The largest absolute distance of a quote from the smile, in volatility.
    double max_error = 0.0;
    int quotes = 0;
    /// The ladder's labels the cell holds no quote at, in ladder order.
    std::vector<std::string> missing_levels;
};

/**
 * @brief The level and the skew of a cell, by least squares of a line through its quotes.
 *
 * The smile is linear in the standardised distance, so the fit is closed form: the level is the
 * mean of the quotes weighted by the design, and the skew is the covariance over the variance of
 * the distances. A cell is fitted when it quotes the money and two further levels, because a line
 * needs three points to say anything about its error; a cell that quotes less is reported with
 * the levels it lacks rather than fitted to too little.
 */
[[nodiscard]] ORES_MARKETDATA_SERVICE_EXPORT ir_vol_cell_fit
fit_cell(const ir_vol_cell_quotes& quotes, const ir_vol_strike_ladder& ladder);

/// The volatility a smile states at a standardised distance.
[[nodiscard]] ORES_MARKETDATA_SERVICE_EXPORT double volatility_at(const ir_vol_smile& smile,
                                                                  double distance);

/// How a blueprint joins two fitted expiries.
enum class expiry_interpolation_rule : unsigned char {
    /// Total normal variance is linear in the time between the two expiries.
    linear_total_variance,
    /// The earlier expiry's volatility is carried through the whole interval.
    flat_forward_variance
};

/// The rule @p code names, or nothing when it names none.
[[nodiscard]] ORES_MARKETDATA_SERVICE_EXPORT std::optional<expiry_interpolation_rule>
interpolation_rule_named(std::string_view code);

/// The code the blueprint states a rule with, such as =linear_total_variance=.
[[nodiscard]] ORES_MARKETDATA_SERVICE_EXPORT std::string_view
code_of(expiry_interpolation_rule rule);

/**
 * @brief The volatility at an expiry that lies between two fitted ones.
 *
 * Nothing when the interpolation states no positive volatility, which a rule that interpolates
 * total variance can do when the earlier expiry's variance exceeds the later one's.
 */
[[nodiscard]] ORES_MARKETDATA_SERVICE_EXPORT std::optional<double>
interpolated_volatility(expiry_interpolation_rule rule,
                        double years,
                        double earlier_years,
                        double earlier_volatility,
                        double later_years,
                        double later_volatility);

/// One fitted expiry of one cell, as the calendar check walks them.
struct ir_vol_expiry_point final {
    std::string expiry;
    double years = 0.0;
    double volatility = 0.0;
};

/// A condition the calibrated surface breaks.
struct ir_vol_violation final {
    std::string kind;
    std::string expiry;
    std::string term;
    std::string level;
    std::string description;
};

/**
 * @brief The calendar check: total normal variance must not fall as the expiry grows.
 *
 * One term and one strike level at a time, walking the fitted expiries shortest first. A surface
 * whose total variance falls with the expiry would let a calendar spread be bought for less than
 * nothing, so each fall is reported against the expiry it starts from.
 */
[[nodiscard]] ORES_MARKETDATA_SERVICE_EXPORT std::vector<ir_vol_violation> calendar_violations(
    std::string_view term, std::string_view level, std::span<const ir_vol_expiry_point> by_expiry);

/**
 * @brief The wing check: a cell's smile must stay positive past its widest quoted level.
 *
 * The smile is a line, so beyond the widest quote it is the fit's own extrapolation: a negative
 * volatility one distance past a wing is a smile no quote supports, and the cell is reported.
 */
[[nodiscard]] ORES_MARKETDATA_SERVICE_EXPORT std::vector<ir_vol_violation>
wing_violations(std::string_view expiry,
                std::string_view term,
                const ir_vol_smile& smile,
                const ir_vol_strike_ladder& ladder);

}

#endif
