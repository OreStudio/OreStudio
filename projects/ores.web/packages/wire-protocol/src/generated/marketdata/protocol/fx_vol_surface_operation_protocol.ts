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
 * @brief How far one quoted pillar is from the calibrated surface.
 */
export interface FxVolPillarFit {
    point: string;
    expiry: string;
    label: string;
    quoted: number;
    fitted: number;
    error: number;
    beyond_tolerance: boolean;
    /**
     * @brief The source quote of the pillar farthest from the fitted value, as an exclusion names
     * it: series=<series id>&point=1Y/25RR. A pillar mixes the quotes of its sources, so an outlier
     * of one source pulls the mix, and this names the quote to exclude.
     */
    worst_quote: string;
}

/**
 * @brief The eSSVI slice one expiry was fitted to: its ATM total variance theta, its skew rho
 * and its curvature psi.
 */
export interface FxVolExpiryFit {
    expiry: string;
    theta: number;
    rho: number;
    psi: number;
}

/**
 * @brief One point of the candidate's grid, as written to the output series.
 */
export interface FxVolGridPoint {
    expiry: string;
    strike: string;
    log_moneyness: number;
    volatility: number;
}

/**
 * @brief One arbitrage condition the calibrated surface breaks.
 */
export interface FxVolViolation {
    kind: string;
    expiry: string;
    description: string;
}

/**
 * @brief A pillar no contributor quoted at the as-of, with the series it read.
 */
export interface FxVolMissingPillar {
    point: string;
    series_ids: string[];
}

/**
 * @brief Calibrates one FX volatility surface blueprint of the caller's party at an as-of and writes the candidate. The recipe is checked before any quote is read. A refusal names what failed, and writes nothing.
 */
export interface CalibrateFxVolSurfaceRequest {
    /**
     * @brief The blueprint to calibrate.
     */
    blueprint_id: string;
    /**
     * @brief The instant the calibration reads its quotes and forwards at.
     */
    as_of: string;
}

/**
 * @brief The candidate the calibration wrote, or why it refused.
 */
export interface CalibrateFxVolSurfaceResponse {
    success: boolean;
    message: string;
    calibration_id: string;
    blueprint_name: string;
    blueprint_version: number;
    as_of: string;
    forward_publish_id: string;
    expiries: FxVolExpiryFit[];
    converged: boolean;
    max_abs_error: number;
    pillars: FxVolPillarFit[];
    grid: FxVolGridPoint[];
    violations: FxVolViolation[];
    missing: FxVolMissingPillar[];
    /**
     * @brief The as-of of the published surface the candidate writes again, when a party's roll
     * forward stands for the blueprint and the as-of. Empty for a fitted candidate.
     *
     * A rolled candidate fits nothing: its expiries, pillars and errors are the published
     * calibration's, so the checker reads the quality of the surface it is asked to publish again.
     */
    rolled_forward_from: string | null;
}

/**
 * @brief Raises, or applies, the publish of a calibrated surface of the caller's party. A call that names no approved request raises a marketdata.fx_vol_surface_publish request for the calibration of the blueprint at the as-of, and records its checks for the decider. A call that names the approved request publishes that calibration and ends the set it replaces. A blueprint with no calibration at the as-of is refused, and nothing is written.
 */
export interface PublishFxVolSurfaceRequest {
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
export interface PublishFxVolSurfaceResponse {
    success: boolean;
    message: string;
    approval_request_id: string;
    state_code: string;
    published_at: string | null;
    published_by: string;
}

/**
 * @brief Reads the subject of a surface publish request: the candidate it authorises, the checks the raise recorded, and what has happened to it since.
 */
export interface GetFxVolSurfacePublishSubjectRequest {
    approval_request_id: string;
}

/**
 * @brief The subject of a surface publish request, or why it cannot be read.
 */
export interface GetFxVolSurfacePublishSubjectResponse {
    success: boolean;
    message: string;
    approval_request_id: string;
    state_code: string;
    blueprint_name: string;
    party_id: string;
    as_of: string;
    calibration_id: string;
    calibration_version: number;
    converged: boolean;
    max_abs_error: number;
    pillars_beyond_tolerance: number;
    violation_count: number;
    published_at: string | null;
    published_by: string;
    superseded_at: string | null;
    superseded_by_request_id: string;
}

/**
 * @brief One point of a published surface: its expiry, its strike and its volatility.
 */
export interface FxVolSurfacePoint {
    expiry: string;
    strike: string;
    volatility: number;
}

/**
 * @brief The state of the publish record the answer was read from.
 */
export interface SurfaceState {
    /**
     * @brief The publish record the surface was read from.
     */
    publish_id: string;
    /**
     * @brief `published`, `withdrawn` or `superseded`.
     *
     * The state is read from the record's own facts rather than stored beside them,
     * so the two cannot disagree. A withdrawn set is still the set the as-of
     * resolves, which is why the grid is answered and the state says it left use.
     */
    state_code: string;
    /**
     * @brief The instant the set left use, or nothing while it is in use.
     */
    ended_at: string | null;
    /**
     * @brief The account that took the set out of use, or empty while it is in use.
     *
     * A supersession is written by the successor's publish and not by a person, so
     * the account is stated for a withdrawal and left empty for a supersession.
     */
    ended_by: string;
}

/**
 * @brief The expiries, the strikes and the points of one published surface.
 */
export interface SurfaceGrid {
    /**
     * @brief The expiries the answer holds, shortest first.
     */
    expiries: string[];
    /**
     * @brief The strikes the answer holds, in the blueprint's order.
     */
    strikes: string[];
    /**
     * @brief The points, expiry by expiry, each expiry's strikes in order.
     */
    points: FxVolSurfacePoint[];
}

/**
 * @brief Reads the published surface of a blueprint of the caller's party: the newest published set at or before the as-of, exactly as it was published. Naming an expiry reads that expiry across the strikes; naming a strike reads that strike across the expiries. A candidate is never read.
 */
export interface GetPublishedFxVolSurfaceRequest {
    blueprint_id: string;
    as_of: string;
    /**
     * @brief The expiry to slice at, such as 3M, or empty for every expiry.
     */
    expiry: string;
    /**
     * @brief The strike to slice at, such as ATM or DEL/Spot/Put/25, or empty for every strike.
     */
    strike: string;
}

/**
 * @brief The published surface, or the slice of it asked for, and the publish it answers from.
 */
export interface GetPublishedFxVolSurfaceResponse {
    success: boolean;
    message: string;
    blueprint_name: string;
    /**
     * @brief The smile model the surface was calibrated with, such as ssvi.
     */
    model: string;
    /**
     * @brief What a strike column means: `delta` when the strikes are delta codes,
     * `absolute` when they are levels.
     */
    strike_convention: string;
    /**
     * @brief The delta convention the strikes were quoted under, such as spot or
     * forward, and whether they are premium-adjusted. Empty when the strikes are
     * levels.
     */
    delta_type: string;
    /**
     * @brief The server's verdict on the publish's age, not a threshold for a
     * client to apply.
     */
    stale: boolean;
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
     * @brief The record the grid was read from, and whether it is still in use.
     *
     * The grid answers from one record and the record is what a screen names when
     * it takes the set out of use, so the record's own id and its state travel
     * together and not as four loose members.
     */
    state: SurfaceState;
    /**
     * @brief The expiries, the strikes and the fitted volatility at each.
     */
    grid: SurfaceGrid;
}

/**
 * @brief One published surface as the list draws it: what it was fitted to, when
 * it was published, by whom, and the state it is in.
 *
 * The state is read from the record's own facts and is not stored: a surface
 * ends by being superseded, so an instant with the request that replaced it is
 * what says a set is no longer the one in use.
 */
export interface PublishedFxVolSurface {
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
    base_currency_code: string;
    quote_currency_code: string;
    smile_model: string;
    output_series_id: string;
    /**
     * @brief The series the surface was published into, which is the key its points
     * are read back under.
     */
    series_uri: string;
    calibration_id: string;
    calibration_version: number;
    converged: boolean;
    /**
     * @brief The largest absolute error of the fit, so a row states how well the
     * surface fits the quotes it was built from.
     */
    max_abs_error: number;
    pillars_beyond_tolerance: number;
    violation_count: number;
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
    superseded_as_of: string | null;
}

/**
 * @brief The shape of one published set, for the small plot of its line in the
 * list: the at the money
 * volatility of each expiry, in the order of the expiries.
 *
 * It travels beside the rows and not in them: a set whose points do not read
 * has no shape, and its row is whole without one.
 */
export interface PublishedFxVolSurfaceShape {
    publish_id: string;
    values: number[];
}

/**
 * @brief The published surfaces the filters select, newest first.
 *
 * The total is the size of the whole filtered set and not of the page, so a
 * screen can page without a second read.
 */
export interface ListPublishedFxVolSurfacesRequest {
    /**
     * @brief The party whose surfaces are wanted. Empty asks across the parties the
     * caller can see.
     */
    party_id: string;
    /**
     * @brief Text the blueprint's name must hold, matched without case. Empty
     * matches every surface.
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
 * @brief The rows of the published surface list, the one in use first and
 * newest published instant first within each state.
 */
export interface ListPublishedFxVolSurfacesResponse {
    surfaces: PublishedFxVolSurface[];
    /**
     * @brief The shape of each row of the page that has one, by its publish id.
     */
    shapes: PublishedFxVolSurfaceShape[];
    total: number;
    success: boolean;
    /**
     * @brief The reason a read was refused. Empty on success.
     */
    message: string;
}

export const subjects = {
    calibrate_fx_vol_surface_request: 'marketdata.v1.ops.calibrate_fx_vol_surface',
    publish_fx_vol_surface_request: 'marketdata.v1.ops.publish_fx_vol_surface',
    get_fx_vol_surface_publish_subject_request:
        'marketdata.v1.ops.get_fx_vol_surface_publish_subject',
    get_published_fx_vol_surface_request: 'marketdata.v1.ops.get_published_fx_vol_surface',
    list_published_fx_vol_surfaces_request: 'marketdata.v1.ops.list_published_fx_vol_surfaces',
} as const;
/**
 * Whether a message needs an established session first. An operation that
 * produces the session cannot present one, so a client reads this rather than
 * assuming every call carries a token.
 */
export const requiresSession = {
    calibrate_fx_vol_surface_request: true,
    publish_fx_vol_surface_request: true,
    get_fx_vol_surface_publish_subject_request: true,
    get_published_fx_vol_surface_request: true,
    list_published_fx_vol_surfaces_request: true,
} as const;
