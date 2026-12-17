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
 * @brief Records how a party resolves a finding of one surface at one as-of.
 *
 * A point of the surface that already carries a resolution at the as-of is
 * refused, and the refusal names the resolution that stands. A reason outside the surface category, or
 * an empty commentary, is refused.
 */
export interface RecordSurfaceResolutionRequest {
    /**
     * @brief The kind of the blueprint: =ir_vol_surface= or =fx_vol_surface=.
     */
    surface_kind: string;
    /**
     * @brief The blueprint of the surface, as a UUID string.
     */
    blueprint_id: string;
    /**
     * @brief The as-of of the calibration the resolution applies to.
     */
    as_of: string;
    /**
     * @brief What the resolution does: =exclude_quote=, =roll_forward=, =override_mark=,
     * =pin_parameter= or =switch_source=.
     */
    resolution_kind: string;
    /**
     * @brief The oresmd address of the quote an exclusion leaves out or of the
     * surface point an override marks, the cell and parameter a pin keeps, as
     * expiry=10Y&term=2Y&parameter=rho, the id of the series a source switch
     * chooses, or empty for a roll forward of the whole surface.
     */
    target: string;
    /**
     * @brief The mark an override writes at its point, as a volatility in the
     * surface's own quotation, or the value a pin keeps. Zero for every other kind.
     */
    value: number;
    /**
     * @brief Why the party resolves the finding: a change reason of the surface
     * category that applies to a new record.
     */
    reason_code: string;
    /**
     * @brief Why, in the person's own words, which the approver of the surface
     * reads.
     */
    commentary: string;
}

/**
 * @brief What the record came to, in the words a screen shows.
 */
export interface RecordSurfaceResolutionResponse {
    /**
     * @brief The resolution recorded, when the act succeeded.
     */
    id: string;
    success: boolean;
    /**
     * @brief The reason the record was refused. Empty on success.
     */
    message: string;
}

/**
 * @brief Withdraws a resolution that stands, so the next calibration does not
 * apply it.
 */
export interface WithdrawSurfaceResolutionRequest {
    /**
     * @brief The resolution to withdraw.
     */
    id: string;
    /**
     * @brief Why the resolution stops standing: a change reason of the surface
     * category that applies to a delete.
     */
    reason_code: string;
    /**
     * @brief Why, in the person's own words.
     */
    commentary: string;
}

/**
 * @brief What the withdrawal came to, in the words a screen shows.
 */
export interface WithdrawSurfaceResolutionResponse {
    success: boolean;
    /**
     * @brief The reason the withdrawal was refused. Empty on success.
     */
    message: string;
}

export const subjects = {
    record_surface_resolution_request: 'marketdata.v1.ops.record_surface_resolution',
    withdraw_surface_resolution_request: 'marketdata.v1.ops.withdraw_surface_resolution',
} as const;
/**
 * Whether a message needs an established session first. An operation that
 * produces the session cannot present one, so a client reads this rather than
 * assuming every call carries a token.
 */
export const requiresSession = {
    record_surface_resolution_request: true,
    withdraw_surface_resolution_request: true,
} as const;
