/** -*- mode: typescript-ts-mode; tab-width: 4; indent-tabs-mode: nil -*-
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
/**
 * AUTO-GENERATED FILE - DO NOT EDIT MANUALLY
 * Template: ts_protocol.ts.mustache
 * To modify, update the template and regenerate.
 */
/**
 * @brief The smile fitted to one cell's quotes: its level at the money, its skew and how far its
 * quotes are from it.
 */
export interface IrVolCellFit {
    expiry: string;
    term: string;
    /**
     * @brief The normal volatility at the money, which is the cell's smile at a distance of zero.
     */
    at_money: number;
    /**
     * @brief The slope of the smile per standardised distance from the money.
     */
    skew: number;
    /**
     * @brief The largest absolute error of a quote of this cell, in volatility.
     */
    max_error: number;
    beyond_tolerance: boolean;
    /**
     * @brief How many of the cell's strike levels were quoted and fitted.
     */
    quotes: number;
}

/**
 * @brief One point of the calibrated surface: a cell's volatility at a strike level of the
 * blueprint's output grid.
 */
export interface IrVolSurfacePoint {
    expiry: string;
    term: string;
    strike_level: string;
    volatility: number;
}

/**
 * @brief One arbitrage condition the calibrated surface breaks.
 */
export interface IrVolViolation {
    /**
     * @brief The condition broken, such as calendar or wing.
     */
    kind: string;
    expiry: string;
    term: string;
    strike_level: string;
    description: string;
}

/**
 * @brief A cell no contributor quoted, and the strike levels its series lacks.
 */
export interface IrVolMissingCell {
    expiry: string;
    term: string;
    missing_levels: string[];
}

/**
 * @brief Fits the party's interest rate volatility surface blueprint at an as-of, writes the
 * candidate grid and its checks, and answers what the record holds.
 */
export interface CalibrateIrVolSurfaceRequest {
    /**
     * @brief The blueprint to calibrate.
     */
    blueprint_id: string;
    /**
     * @brief The instant the calibration reads its quotes at.
     */
    as_of: string;
}

/**
 * @brief The candidate the calibration wrote, or why it refused.
 */
export interface CalibrateIrVolSurfaceResponse {
    success: boolean;
    message: string;
    calibration_id: string;
    blueprint_name: string;
    blueprint_version: number;
    as_of: string;
    max_cell_error: number;
    cells_beyond_tolerance: number;
    /**
     * @brief Each fitted cell, shortest expiry first and, within an expiry, shortest term first.
     */
    cells: IrVolCellFit[];
    /**
     * @brief The surface's points, in the order of the cells and, within a cell, from the lowest
     * strike level to the highest.
     */
    grid: IrVolSurfacePoint[];
    violations: IrVolViolation[];
    missing: IrVolMissingCell[];
}

export const subjects = {
    calibrate_ir_vol_surface_request: 'marketdata.v1.ops.calibrate_ir_vol_surface',
} as const;
/**
 * Whether a message needs an established session first. An operation that
 * produces the session cannot present one, so a client reads this rather than
 * assuming every call carries a token.
 */
export const requiresSession = {
    calibrate_ir_vol_surface_request: true,
} as const;
