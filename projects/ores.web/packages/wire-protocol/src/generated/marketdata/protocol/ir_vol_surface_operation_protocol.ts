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
 * @brief The smile fitted to one cell's quotes, an eSSVI slice: its level at the money, its rho
 * and its psi, and how far its quotes are from it.
 */
export interface IrVolCellFit {
    expiry: string;
    term: string;
    /**
     * @brief The normal volatility at the money, which is the cell's smile at a distance of zero.
     */
    at_money: number;
    /**
     * @brief The slice's rho, the sign and share of its skew, in (-1, 1).
     */
    rho: number;
    /**
     * @brief The slice's psi, theta times its curvature phi, in total normal variance per unit of
     * money.
     */
    psi: number;
    /**
     * @brief The largest absolute error of a quote of this cell, in volatility.
     */
    max_error: number;
    beyond_tolerance: boolean;
    /**
     * @brief How many of the cell's strike levels were quoted and fitted.
     */
    quotes: number;
    /**
     * @brief The address of the quote the smile misses most, the one max_error is measured at.
     *
     * A cell beyond tolerance is usually one outlier, and this is the quote a party excludes to
     * resolve it.
     */
    worst_quote: string;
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
    /**
     * @brief The addresses of the source quotes the fit left out, because a party's resolution
     * that stands for the blueprint and the as-of excludes them.
     */
    excluded_quotes: string[];
    /**
     * @brief The addresses of the surface points that carry a party's mark in place of what the fit
     * states, because an override that stands for the blueprint and the as-of names them.
     */
    overridden_points: string[];
    /**
     * @brief The cells and parameters the fit kept at a party's value, as
     * expiry=10Y&term=2Y&parameter=rho, because a pin that stands for the blueprint and the as-of
     * names them.
     */
    pinned_parameters: string[];
    /**
     * @brief The oresmd address of the series the surface is written to. A point of the surface is
     * this address with the point's expiry, term and strike level, which an override names.
     */
    output_series: string;
    /**
     * @brief The id of the series the fit read its quotes from: the blueprint's source, or the series
     * a source switch that stands for the blueprint and the as-of chose.
     */
    source_series_id: string;
    /**
     * @brief The as-of of the published surface the candidate writes again, when a party's roll
     * forward stands for the blueprint and the as-of. Empty for a fitted candidate.
     *
     * A rolled candidate fits no cell, so its cells, its cell error and its count of cells beyond
     * tolerance are empty or zero: they say nothing about the copied surface's quality.
     */
    rolled_forward_from: string | null;
}

/**
 * @brief Raises, or applies, the publish of a calibrated surface of the caller's party. A call that
 * names no approved request raises a marketdata.ir_vol_surface_publish request for the calibration
 * of the blueprint at the as-of, and records its checks for the decider. A call that names the
 * approved request publishes that calibration and ends the set it replaces. A blueprint with no
 * calibration at the as-of is refused, and nothing is written.
 */
export interface PublishIrVolSurfaceRequest {
    blueprint_id: string;
    as_of: string;
    /**
     * @brief The approved request this call applies, or empty to raise one.
     */
    approval_request_id: string;
    /**
     * @brief Why the surface should be published, for the decider to read.
     */
    reason: string;
}

/**
 * @brief What the call did: raised a request, published a surface, or refused and why.
 */
export interface PublishIrVolSurfaceResponse {
    success: boolean;
    message: string;
    approval_request_id: string;
    state_code: string;
    published_at: string | null;
    published_by: string;
}

/**
 * @brief Reads the subject of a surface publish request: the candidate it authorises, the checks
 * the raise recorded, and what has happened to it since.
 */
export interface GetIrVolSurfacePublishSubjectRequest {
    approval_request_id: string;
}

/**
 * @brief The subject of a surface publish request, or why it cannot be read.
 */
export interface GetIrVolSurfacePublishSubjectResponse {
    success: boolean;
    message: string;
    approval_request_id: string;
    state_code: string;
    blueprint_name: string;
    party_id: string;
    as_of: string;
    calibration_id: string;
    calibration_version: number;
    max_cell_error: number;
    cells_beyond_tolerance: number;
    violation_count: number;
    missing_cell_count: number;
    published_at: string | null;
    published_by: string;
    superseded_at: string | null;
    superseded_by_request_id: string;
}

/**
 * @brief One point of a published surface: its expiry, its term, its strike level and its
 * volatility.
 */
export interface IrVolPublishedPoint {
    expiry: string;
    term: string;
    strike_level: string;
    volatility: number;
}

/**
 * @brief Reads the published surface of a blueprint of the caller's party: the newest published set
 * at or before the as-of, exactly as it was published. Naming an expiry or a term reads that slice
 * of it. A candidate is never read.
 */
export interface GetPublishedIrVolSurfaceRequest {
    blueprint_id: string;
    as_of: string;
    /**
     * @brief The expiry to slice at, such as 3M, or empty for every expiry.
     */
    expiry: string;
    /**
     * @brief The swap term to slice at, such as 5Y, or empty for every term.
     */
    term: string;
}

/**
 * @brief The published surface, or the slice of it asked for, and the publish it answers from.
 */
export interface GetPublishedIrVolSurfaceResponse {
    success: boolean;
    message: string;
    blueprint_name: string;
    /**
     * @brief The smile model the surface was calibrated with, such as normal_essvi.
     */
    model: string;
    publish_request_id: string;
    as_of: string;
    /**
     * @brief The series the surface is published into.
     *
     * Every publish of a blueprint writes this series, so it names the surface a
     * slice belongs to rather than the publish the answer answers from.
     */
    series_id: string;
    published_at: string | null;
    published_by: string;
    superseded_at: string | null;
    /**
     * @brief The expiries the answer holds, shortest first.
     */
    expiries: string[];
    /**
     * @brief The terms the answer holds, shortest first.
     */
    terms: string[];
    /**
     * @brief The strike levels the answer holds, in the blueprint's order.
     */
    strike_levels: string[];
    /**
     * @brief The points, expiry by expiry, each expiry's terms in order and each term's strike levels
     * from the lowest to the highest.
     */
    points: IrVolPublishedPoint[];
}

/**
 * @brief One published interest rate surface as the list draws it: what it was
 * fitted to, when it was published, by whom, and the state it is in.
 *
 * The state is read from the record's own facts and is not stored: a surface ends
 * by being superseded, so an instant with the request that replaced it is what
 * says a set is no longer the one in use.
 */
export interface PublishedIrVolSurface {
    publish_id: string;
    /**
     * @brief The approval request whose subject this surface is.
     */
    request_id: string;
    /**
     * @brief The act of publishing the set belongs to, or empty for a set published
     * before an act was recorded.
     */
    publication_id: string;
    party_id: string;
    /**
     * @brief The party's short code, so a row names its party rather than its id.
     */
    party: string;
    blueprint_id: string;
    blueprint_name: string;
    /**
     * @brief The currency the surface is a ladder of, which is what its rows are
     * read by.
     */
    currency_code: string;
    volatility_type: string;
    smile_model: string;
    output_series_id: string;
    /**
     * @brief The series the surface was published into, which is the key its points
     * are read back under.
     */
    series_uri: string;
    calibration_id: string;
    calibration_version: number;
    /**
     * @brief The largest absolute error of the fit, so a row states how well the
     * surface fits the quotes it was built from.
     */
    max_cell_error: number;
    cells_beyond_tolerance: number;
    violation_count: number;
    missing_cell_count: number;
    as_of: string;
    published_by: string;
    published_at: string;
    /**
     * @brief `published` while the set is the one in use, `superseded` once a later
     * set of the same series replaced it.
     */
    state_code: string;
    superseded_at: string | null;
    superseded_by_request_id: string;
}

/**
 * @brief The shape of one published set, for the small plot of its line in the
 * list: the at the money
 * volatility of each expiry at the middle term, in the order of the expiries.
 *
 * It travels beside the rows and not in them: a set whose points do not read
 * has no shape, and its row is whole without one.
 */
export interface PublishedIrVolSurfaceShape {
    publish_id: string;
    values: number[];
}

/**
 * @brief The published interest rate surfaces the filters select, the one in use
 * first and newest published instant first within each state.
 *
 * The total is the size of the whole filtered set and not of the page, so a screen
 * can page without a second read.
 */
export interface ListPublishedIrVolSurfacesRequest {
    /**
     * @brief The party whose surfaces are wanted. Empty asks across the parties the
     * caller can see.
     */
    party_id: string;
    /**
     * @brief Text the blueprint's name or its currency must hold, matched without
     * case. Empty matches every surface.
     */
    search: string;
    /**
     * @brief Whether a superseded surface is drawn beside the one in use.
     */
    include_ended: boolean;
    /**
     * @brief The act of publishing whose surfaces are wanted. Empty asks for the
     * surfaces of every act, so an act page reads the surface sets it moved in one
     * call.
     */
    publication_id: string;
    /**
     * @brief The surfaces wanted, by their own ids, so a screen that holds the produced
     * objects of one health reads their surfaces in one call. Empty asks for every surface.
     */
    publish_id_one_of: string[];
    offset: number;
    limit: number;
}

/**
 * @brief The rows of the published interest rate surface list, the one in use
 * first and newest published instant first within each state.
 */
export interface ListPublishedIrVolSurfacesResponse {
    surfaces: PublishedIrVolSurface[];
    /**
     * @brief The shape of each row of the page that has one, by its publish id.
     */
    shapes: PublishedIrVolSurfaceShape[];
    total: number;
    success: boolean;
    /**
     * @brief The reason a read was refused. Empty on success.
     */
    message: string;
}

export const subjects = {
    calibrate_ir_vol_surface_request: 'marketdata.v1.ops.calibrate_ir_vol_surface',
    publish_ir_vol_surface_request: 'marketdata.v1.ops.publish_ir_vol_surface',
    get_ir_vol_surface_publish_subject_request:
        'marketdata.v1.ops.get_ir_vol_surface_publish_subject',
    get_published_ir_vol_surface_request: 'marketdata.v1.ops.get_published_ir_vol_surface',
    list_published_ir_vol_surfaces_request: 'marketdata.v1.ops.list_published_ir_vol_surfaces',
} as const;
/**
 * Whether a message needs an established session first. An operation that
 * produces the session cannot present one, so a client reads this rather than
 * assuming every call carries a token.
 */
export const requiresSession = {
    calibrate_ir_vol_surface_request: true,
    publish_ir_vol_surface_request: true,
    get_ir_vol_surface_publish_subject_request: true,
    get_published_ir_vol_surface_request: true,
    list_published_ir_vol_surfaces_request: true,
} as const;
