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
#ifndef ORES_MARKETDATA_SERVICE_APP_IR_VOL_SURFACE_GRID_HPP
#define ORES_MARKETDATA_SERVICE_APP_IR_VOL_SURFACE_GRID_HPP

#include "ores.marketdata.api/datum/market_datum.hpp"
#include "ores.marketdata.service/app/ir_vol_surface_calibration_fit.hpp"
#include "ores.marketdata.service/export.hpp"
#include <expected>
#include <optional>
#include <string>
#include <string_view>
#include <vector>

namespace ores::marketdata::service::app {

/// One point of an interest rate surface as the store holds it: a cell and a strike level of it.
struct ir_vol_grid_point final {
    std::string expiry;
    std::string term;
    std::string level;
    double volatility = 0.0;
};

/**
 * @brief A surface, or a slice of it, with its three axes in order.
 *
 * The axes are the blueprint's own: expiries and terms by their length, shortest first, and strike
 * levels in the order the grid lists them, from the lowest distance to the highest.
 */
struct ir_vol_grid final {
    std::vector<std::string> expiries;
    std::vector<std::string> terms;
    std::vector<std::string> levels;
    /// Cell by cell, each cell's strike levels in order.
    std::vector<ir_vol_grid_point> points;
};

/// Where a published point sits on its blueprint's grid: a swaption's expiry, term and strike
/// level, or a cap's maturity, index tenor and absolute strike. None for a point off the grid.
[[nodiscard]] ORES_MARKETDATA_SERVICE_EXPORT std::optional<ir_vol_grid_point>
grid_point_of(const ores::marketdata::datum::market_datum& point,
              const ir_vol_strike_ladder& levels,
              double volatility);

/// The grid a blueprint's surface is written on, as the blueprint states it.
struct ir_vol_surface_axes final {
    std::string_view expiries;
    std::string_view terms;
    std::string_view levels;
    std::string_view smile_model;
};

/// A surface point an override names: the datum it is written as, its address, and its place.
struct ir_vol_marked_point final {
    ores::marketdata::datum::market_datum datum;
    std::string address;
    ir_vol_grid_point point;
};

/**
 * @brief The point of a surface an override names, read from its oresmd address.
 *
 * Refuses an address the grammar does not admit, a point of another series than @p output_series,
 * and a point the blueprint's grid does not name. The address answered is the codec's own
 * spelling, so two spellings of one point are one point.
 */
[[nodiscard]] ORES_MARKETDATA_SERVICE_EXPORT std::expected<ir_vol_marked_point, std::string>
marked_point_of(const std::string& address,
                const ores::marketdata::datum::market_datum& output_series,
                const ir_vol_surface_axes& axes,
                double mark);

/// A parameter of a cell's smile a pin keeps: the cell, the parameter, and the text that names
/// them, as expiry=10Y&term=2Y&parameter=rho.
struct ir_vol_pin final {
    std::string expiry;
    std::string term;
    std::string parameter;
    std::string target;
};

/**
 * @brief The cell and parameter a pin names, read from its target.
 *
 * The target is expiry=<tenor>&term=<tenor>&parameter=<rho or psi>. Refuses a target of another
 * shape, a cell the blueprint's grid does not name, a parameter other than rho and psi, a rho
 * outside essvi_rho_bound and a psi that is not positive. The target answered is in that order,
 * so two spellings of one pin are one pin.
 */
[[nodiscard]] ORES_MARKETDATA_SERVICE_EXPORT std::expected<ir_vol_pin, std::string>
pin_of(const std::string& target, const ir_vol_surface_axes& axes, double value);

/**
 * @brief Orders a surface's points on its blueprint's grid and cuts the slice asked for.
 *
 * A non-empty @p expiry keeps that expiry across the terms and the strike levels, and a non-empty
 * @p term keeps that term across the expiries. Refuses a point the grid does not name, a slice the
 * surface does not hold, and an axis value that is not a tenor or a strike level. A
 * pass_through surface's strike levels are absolute strikes, read by cap_strike_ladder_from.
 */
[[nodiscard]] ORES_MARKETDATA_SERVICE_EXPORT std::expected<ir_vol_grid, std::string>
ir_vol_surface_grid_of(std::vector<ir_vol_grid_point> points,
                       std::string_view expiries,
                       std::string_view terms,
                       std::string_view levels,
                       const std::string& expiry,
                       const std::string& term,
                       std::string_view smile_model = "normal_essvi");

}

#endif
