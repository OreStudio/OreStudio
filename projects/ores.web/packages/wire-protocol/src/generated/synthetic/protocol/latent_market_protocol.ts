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
 * @brief One check of a latent object, with its grade and why it has it.
 */
export interface LatentCheckState {
    /** @brief The name of the check: inputs, range, motion, calendar, butterfly, views or view_distance. */
    code: string;
    /** @brief `green`, `amber` or `red`. */
    grade: string;
    /** @brief Why the check is not green; empty for a green check. */
    reason: string;
    /** @brief The parts of the object the check fails on: labels of values, expiries or views; none when the check names no part. */
    where: string[];
}

/**
 * @brief One value a latent object states now.
 */
export interface LatentValuePoint {
    /** @brief What the value is of, such as the tenor of a pillar. */
    label: string;
    /** @brief The value. */
    value: number;
}

/**
 * @brief One vendor view of a latent object, as its last step left it.
 */
export interface LatentViewState {
    /** @brief The identifier of the contributor the view is of. */
    name: string;
    /** @brief The points the view quotes each step. */
    expected: number;
    /** @brief The points it stated a value for in the last step. */
    delivered: number;
    /** @brief The points among those that repeat the value before. */
    stale: number;
    /** @brief The distance of its worst fresh point from the clean value of that point. */
    distance: number;
    /** @brief The most the profile of the view lets that point depart from its clean value. */
    allowed: number;
    /** @brief The view's noise profile: the standard deviation of its noise at an ATM point of one year, in the volatility its surface quotes. */
    noise: number;
    /** @brief The view's noise profile: how much larger its noise is on a wing. */
    wing_widening: number;
    /** @brief The view's noise profile: how much larger its noise is for each year past one. */
    expiry_widening: number;
    /** @brief The view's noise profile: the step it rounds its quotes to; zero for none. */
    quote_step: number;
    /** @brief The view's noise profile: the chance a point is not published at a step. */
    missing_probability: number;
    /** @brief The view's noise profile: the chance a point repeats its last value. */
    stale_probability: number;
    /** @brief The view's noise profile: the chance a point is off by the outlier size. */
    outlier_probability: number;
    /** @brief The view's noise profile: how far an outlier is off, in volatility. */
    outlier_size: number;
    /** @brief The view's noise profile: its persistent offset of every point, in volatility. */
    bias: number;
}

/**
 * @brief One change of the grade of a check, within the last hour.
 */
export interface LatentCheckChange {
    /** @brief When the grade changed. */
    at: string;
    /** @brief The check that changed. */
    code: string;
    /** @brief The grade it changed to. */
    grade: string;
    /** @brief Why, as the check stated it then. */
    reason: string;
    /** @brief The grade the check had before the change. */
    from: string;
}

/**
 * @brief One variance factor of the state a surface's law read.
 */
export interface LatentLawFactor {
    /** @brief The variance the factor contributes now, a year; below zero for a deviation under its mean. */
    variance: number;
    /** @brief The variance the factor reverts to, a year. */
    long_run_variance: number;
    /** @brief How fast the factor reverts, a year; zero for none. */
    reversion: number;
    /** @brief How much the factor's forward variances move, a year. */
    volatility_of_variance: number;
    /** @brief The correlation of the factor's moves with the underlying's. */
    correlation: number;
}

/**
 * @brief One eSSVI slice: its ATM total variance, its correlation and its curvature.
 */
export interface LatentLawSlice {
    /** @brief The ATM total variance. */
    theta: number;
    /** @brief The correlation, which sets the skew. */
    rho: number;
    /** @brief The curvature, the slice's width in total variance. */
    psi: number;
}

/**
 * @brief How a surface's law reads one expiry: the smile, its parts, the slices and the bounds that held them.
 */
export interface LatentLawExpiry {
    /** @brief The expiry, as the surface names it. */
    expiry_id: string;
    /** @brief The expiry in years. */
    years: number;
    /** @brief The ATM volatility the state forecasts to the expiry. */
    atm_volatility: number;
    /** @brief The law's skew of the implied volatility in log-moneyness at the money. */
    skew: number;
    /** @brief The law's curvature of the implied volatility in log-moneyness at the money. */
    curvature: number;
    /** @brief The forward variance expansion's part of the skew; the rest is the independent part's. */
    expansion_skew: number;
    /** @brief The forward variance expansion's part of the curvature; the rest is the independent part's. */
    expansion_curvature: number;
    /** @brief The independent part's skewness over the expiry's days, as held. */
    skewness: number;
    /** @brief The independent part's excess kurtosis over the expiry's days, as held. */
    excess_kurtosis: number;
    /** @brief The eSSVI slice matched to the law's ATM variance, skew and curvature, before any bound. */
    matched: LatentLawSlice;
    /** @brief The slice after the bounds: the target the surface follows. */
    held: LatentLawSlice;
    /** @brief The bounds that shaped the reading: gram_charlier, curvature_floor, rho_bound, psi_floor, butterfly, calendar. */
    held_by: string[];
    /** @brief The slice the surface quotes now. */
    quoted: LatentLawSlice;
}

/**
 * @brief A setting a surface's law reads, with its value, where it is set and whether it acted.
 */
export interface LatentLawSetting {
    /** @brief A stable name a reader labels. */
    name: string;
    /** @brief The setting's value. */
    value: number;
    /** @brief The source file that fixes the value: every setting is fixed in code today. */
    set_in: string;
    /** @brief The bound the setting acts through, or empty for a setting that bounds nothing. */
    bound: string;
    /** @brief Whether the bound acted on some expiry at the last reading. */
    acted: boolean;
}

/**
 * @brief The state a surface's law read at its last sample and how the law read each expiry.
 */
export interface LatentLaw {
    /** @brief The source name of the series whose state the law read. */
    underlying: string;
    /** @brief The state's variance factors. */
    factors: LatentLawFactor[];
    /** @brief The correlation of the factors' moves with one another. */
    factor_correlation: number;
    /** @brief The independent part's daily skewness. */
    skewness: number;
    /** @brief The independent part's daily excess kurtosis. */
    excess_kurtosis: number;
    /** @brief How the law read each expiry, in expiry order. */
    expiries: LatentLawExpiry[];
    /** @brief Every setting the law reads. */
    settings: LatentLawSetting[];
}

/**
 * @brief One latent object of the generator, with its state, its values now and its checks.
 */
export interface LatentObject {
    /** @brief The source name of the object, which is its own. */
    name: string;
    /** @brief `fx_spot`, `ir_curve`, `fx_vol_surface`, `swaption_vol_surface`,
     * `cap_floor_vol_surface`, `derived_fx_vol` or `derived_ir_vol`. */
    kind: string;
    /** @brief `running` when the generator runs the object now, and `stopped` otherwise. An object with no sample states the state of its node, which is also `starved` or `failing`. */
    state: string;
    /** @brief The worst grade among the checks: `green`, `amber` or `red`; `none` when the generator holds no sample. */
    health: string;
    /** @brief Why the generator holds no sample of the object; empty when it holds one. */
    reason: string;
    /** @brief The instant of the last sample the object stated. */
    observed_at: string;
    /** @brief The instant of the first sample the generator holds of the object; the checks are known from then. */
    watched_since: string;
    /** @brief The values of the last sample; none when the object produced nothing. */
    values: LatentValuePoint[];
    /** @brief The vendor views of a surface; none for another kind. */
    views: LatentViewState[];
    /** @brief The checks that apply to the object, each with its grade now. */
    checks: LatentCheckState[];
    /** @brief The changes of the checks over the last hour, the oldest first. */
    changes: LatentCheckChange[];
    /** @brief How a surface's law read its underlying's state at the last sample; none for an object that follows no law. */
    law: LatentLaw | null;
}

/**
 * @brief Request every latent object of the generator, or those of one kind.
 */
export interface GetLatentMarketRequest {
    /** @brief The kind wanted; empty for every kind. */
    kind: string;
}

/**
 * @brief The latent objects asked for, and why there are none when the read was refused.
 */
export interface GetLatentMarketResponse {
    /** @brief Whether the read was answered. */
    success: boolean;
    /** @brief Why the read was refused; empty otherwise. */
    message: string;
    /** @brief The instant the checks were graded at. */
    as_of: string;
    /** @brief The latent objects, in the order of their names. */
    objects: LatentObject[];
}

/**
 * @brief One value of a point of a latent object, at the instant of its sample.
 */
export interface LatentPointAt {
    /** @brief The instant of the sample. */
    at: string;
    /** @brief The value. */
    value: number;
}

/**
 * @brief How one point of a latent object moved over the last hour.
 */
export interface LatentPointPath {
    /** @brief What the point is of, such as the tenor of a pillar. */
    label: string;
    /** @brief Its values over the hour, the oldest first. */
    points: LatentPointAt[];
}

/**
 * @brief The last grading of a latent object where every check was green, against the first
 * after it where one was not.
 */
export interface LatentTurn {
    /** @brief The instant of the last grading where every check was green. */
    last_good_at: string;
    /** @brief The instant of the first grading after it where a check was not green. */
    first_bad_at: string;
    /** @brief The values of the sample graded at the last good instant. */
    last_good: LatentValuePoint[];
    /** @brief The values of the sample graded at the first bad instant. */
    first_bad: LatentValuePoint[];
    /** @brief The checks that were not green at the first bad instant, with where each failed. */
    failed: LatentCheckState[];
}

/**
 * @brief Request the trace of one latent object over its last hour.
 */
export interface GetLatentTraceRequest {
    /** @brief The source name of the object. */
    name: string;
}

/**
 * @brief The trace of one latent object, and why there is none when the read was refused.
 */
export interface GetLatentTraceResponse {
    /** @brief Whether the read was answered. */
    success: boolean;
    /** @brief Why the read was refused; empty otherwise. */
    message: string;
    /** @brief The instant the hour ends at. */
    as_of: string;
    /** @brief How each point of the object moved over the hour, in the order of its points; none when the record holds no value of the hour. */
    paths: LatentPointPath[];
    /** @brief The last good grading against the first bad one, within the record's day; absent when no grading turned from green. */
    turn: LatentTurn | null;
}

export const subjects = {
    get_latent_market_request: 'synthetic.v1.ops.get_latent_market',
    get_latent_trace_request: 'synthetic.v1.ops.get_latent_trace',
} as const;
/**
 * Whether a message needs an established session first. An operation that
 * produces the session cannot present one, so a client reads this rather than
 * assuming every call carries a token.
 */
export const requiresSession = {
    get_latent_market_request: true,
    get_latent_trace_request: true,
} as const;
