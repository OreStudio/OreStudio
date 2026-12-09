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
 * @brief One latent object of the generator, with its state, its values now and its checks.
 */
export interface LatentObject {
    /** @brief The source name of the object, which is its own. */
    name: string;
    /** @brief `fx_spot`, `ir_curve`, `fx_vol_surface`, `derived_fx_vol` or `derived_ir_vol`. */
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
 * @brief One latent object as the history kept it at one instant.
 */
export interface LatentHistorySample {
    /** @brief When the history kept the object. */
    sampled_at: string;
    /** @brief The instant of the sample the object was graded from. */
    observed_at: string;
    /** @brief The worst grade among the checks then: `green`, `amber` or `red`. */
    health: string;
    /** @brief The values of the object then, in the order it stated them. */
    values: LatentValuePoint[];
}

/**
 * @brief Request the history of one latent object over the last hours.
 */
export interface GetLatentHistoryRequest {
    /** @brief The source name of the object. */
    object: string;
    /** @brief How many hours back the history is read; the store keeps two days. */
    hours: number;
}

/**
 * @brief The history of one latent object, and the instants its settings changed.
 */
export interface GetLatentHistoryResponse {
    /** @brief Whether the read was answered. */
    success: boolean;
    /** @brief Why the read was refused; empty otherwise. */
    message: string;
    /** @brief The samples a comparison draws: the oldest, the latest and the last graded at or before each change, the oldest first. */
    samples: LatentHistorySample[];
    /** @brief The instants a setting of the object's feed changed over those hours, the oldest first. */
    settings_changed: string[];
}

export const subjects = {
    get_latent_market_request: 'synthetic.v1.ops.get_latent_market',
    get_latent_history_request: 'synthetic.v1.ops.get_latent_history',
} as const;
/**
 * Whether a message needs an established session first. An operation that
 * produces the session cannot present one, so a client reads this rather than
 * assuming every call carries a token.
 */
export const requiresSession = {
    get_latent_market_request: true,
    get_latent_history_request: true,
} as const;
