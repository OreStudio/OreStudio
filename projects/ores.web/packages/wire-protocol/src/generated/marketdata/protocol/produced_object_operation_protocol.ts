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
 * @brief The data a message of a build is about: a curve, a spot or a funding curve.
 */
export interface ProducedMessageAbout {
    /**
     * @brief `curve`, `fx_spot` or `funding_curve`, or nothing when the message names no data.
     */
    kind: string;
    /**
     * @brief The subject of the curve, the pair of the spot, or the currency with no funding curve.
     */
    key: string;
    /**
     * @brief What a person calls the data, or nothing when the store no longer names it.
     */
    name: string;
    /**
     * @brief The party the data is of.
     */
    party_id: string;
}

/**
 * @brief One message of the last attempt to build an object.
 */
export interface ProducedBuildMessage {
    /**
     * @brief `error` for a build that was refused, `warning` for one that waits on an input.
     */
    severity: string;
    /**
     * @brief The instant of the attempt.
     */
    at: string;
    /**
     * @brief The step of the lifecycle that said it: `raise` or `apply`.
     */
    step: string;
    /**
     * @brief The stable name of the message: `refused` or `deferred`.
     */
    code: string;
    /**
     * @brief The text a person reads.
     */
    text: string;
    /**
     * @brief The data the message is about, which a screen links.
     */
    about: ProducedMessageAbout;
}

/**
 * @brief One thing a build measures of itself: a value against a limit, with a grade.
 */
export interface ProducedMeasure {
    /**
     * @brief The stable name of the measure, such as fit_error_worst.
     */
    code: string;
    value: number;
    limit: number;
    /**
     * @brief Which side of its limit the value must stay on: `at_most` or `at_least`.
     */
    sense: string;
    /**
     * @brief What the value counts or is measured in, such as volatility or pillars.
     */
    unit: string;
    /**
     * @brief `green`, `amber` or `red`.
     */
    grade: string;
    /**
     * @brief The points of the object the measure names. Empty for a green measure.
     */
    where: string[];
    /**
     * @brief The messages the measure is graded from. Only the measure of the last build
     * states any: the messages of the last attempt to build the object, when it came after
     * the set in use and moved no set.
     */
    messages: ProducedBuildMessage[];
}

/**
 * @brief The series a set was written to. Both fields are empty for a kind that writes none.
 */
export interface ProducedSeries {
    id: string;
    /**
     * @brief The address of the series.
     */
    uri: string;
    /**
     * @brief The provider of the series, which tells apart the series of one address. Empty
     * where the read does not state it.
     */
    provider: string;
}

/**
 * @brief The name of another produced object, with what a screen needs to open it.
 */
export interface ProducedObjectRef {
    kind: string;
    subject_id: string;
    party_id: string;
    /**
     * @brief The name a person knows the object by. The subject where the object has no set
     * in use.
     */
    name: string;
    /**
     * @brief Whether the object has a set in use. An input with none makes its readers red.
     */
    in_use: boolean;
    /**
     * @brief The series of the object, stated for a spot, whose page is the page of its series.
     */
    series: ProducedSeries;
}

/**
 * @brief A fault an object takes from an object it reads, with where the fault arose.
 */
export interface ProducedInheritedIssue {
    /**
     * @brief The object in which the fault arose, which is the one to repair.
     */
    source: ProducedObjectRef;
    /**
     * @brief The measure of the source that is not green, or `not_built`.
     */
    measure: string;
    grade: string;
    /**
     * @brief The shortest path from the object to the source: it starts at the input the
     * object reads and ends at the source.
     */
    chain: ProducedObjectRef[];
}

/**
 * @brief One produced object in use, with the health of its build.
 */
export interface ProducedObject {
    /**
     * @brief `curve`, `fx_forward`, `fx_vol_surface`, `ir_vol_surface` or `fx_spot`.
     */
    kind: string;
    /**
     * @brief `fx` or `rates`.
     */
    asset_class: string;
    /**
     * @brief The name a person knows the object by: the curve's or the blueprint's name, or the
     * pair of a forward ladder.
     */
    name: string;
    /**
     * @brief What the object is a set of: a bootstrap configuration, a blueprint or a pair.
     */
    subject_id: string;
    /**
     * @brief The publish record that put the set in use.
     */
    publish_id: string;
    party_id: string;
    /**
     * @brief The party's short code, for a row a person reads.
     */
    party: string;
    /**
     * @brief The series the set was written to, so a screen links the stored data.
     */
    series: ProducedSeries;
    /**
     * @brief The instant the build read its inputs at.
     */
    as_of: string;
    /**
     * @brief The instant the set was put in use.
     */
    built_at: string;
    /**
     * @brief How far a person can trust the object: `green`, `amber` or `red`, the worse of
     * its own grade and of every issue it inherits. `none` when the build states no measure
     * and the object inherits nothing.
     */
    health: string;
    /**
     * @brief The grade of the object's own build, from its measures. `none` when the build
     * states no measure.
     */
    own_health: string;
    measures: ProducedMeasure[];
    /**
     * @brief The produced objects the object reads.
     */
    inputs: ProducedObjectRef[];
    /**
     * @brief The faults the object takes from what it reads, at any depth.
     */
    inherited: ProducedInheritedIssue[];
}

/**
 * @brief How many objects of one asset class and kind have one health.
 */
export interface ProducedHealthCount {
    asset_class: string;
    kind: string;
    health: string;
    count: number;
}

/**
 * @brief How many objects of one asset class state a measure, and how many are not green
 * on it.
 */
export interface ProducedMeasureCount {
    code: string;
    asset_class: string;
    stated: number;
    not_green: number;
}

/**
 * @brief One input a party has no data for, and the objects that were never built for the
 * lack of it. Each such object is a failure and is among the produced objects too: the
 * party holds its blueprint. The lack names the one input behind them.
 */
export interface ProducedLack {
    /**
     * @brief What is missing: `fx_spot` for a spot that was never observed, `funding_curve` for a currency with no funding curve.
     */
    kind: string;
    /**
     * @brief The pair of the spot, or the currency of the funding curve.
     */
    key: string;
    /**
     * @brief The kind of the objects the lack stops, such as fx_forward.
     */
    object_kind: string;
    /**
     * @brief The asset class of those objects.
     */
    asset_class: string;
    /**
     * @brief The party that lacks the input.
     */
    party_id: string;
    /**
     * @brief The short code of the party.
     */
    party: string;
    /**
     * @brief The names of the objects that were never built for the lack of the input, by name.
     */
    objects: string[];
}

/**
 * @brief The produced objects in use that the filters select, the least healthy first.
 *
 * The total is the size of the whole filtered set and not of the page, so a
 * screen can page without a second read.
 */
export interface ListProducedObjectsRequest {
    /**
     * @brief The party whose objects are wanted. Empty asks across the parties the caller can
     * see.
     */
    party_id: string;
    /**
     * @brief `fx` or `rates`. Empty asks for both.
     */
    asset_class: string;
    /**
     * @brief One kind of object. Empty asks for every kind.
     */
    kind: string;
    /**
     * @brief One health. Empty asks for every health.
     */
    health: string;
    /**
     * @brief Text the name must hold, matched without case. Empty matches every object.
     */
    search: string;
    offset: number;
    limit: number;
}

/**
 * @brief A page of produced objects, red first, then amber, then by name.
 */
export interface ListProducedObjectsResponse {
    objects: ProducedObject[];
    total: number;
    /**
     * @brief The objects by asset class, kind and health. The counts are of the set every
     * filter but the health selects, so a screen states each health beside the one it shows.
     */
    health_counts: ProducedHealthCount[];
    /**
     * @brief Each measure by asset class, over the same set as the health counts: the objects
     * that state it and the ones not green on it.
     */
    measure_counts: ProducedMeasureCount[];
    /**
     * @brief The inputs the parties have no data for, over the set the asset class, the kind and the search select. The health and the page do not narrow them.
     */
    lacks: ProducedLack[];
    success: boolean;
    /**
     * @brief The reason a read was refused. Empty on success.
     */
    message: string;
}

/**
 * @brief One series the points of a derived series were made from.
 *
 * It is one step of the trace of a quote: a person who reads a derived quote
 * follows this to the page of the source, and from a derived source to its own
 * sources.
 */
export interface SeriesSource {
    series_id: string;
    /**
     * @brief The address of the source series, which opens its page. Empty when the
     * caller cannot read the series.
     */
    oresmd_uri: string;
    provider_code: string;
    /**
     * @brief The method that makes the source: `OBSERVED` for a series that
     * arrives, and the name of the derivation for one that is made.
     */
    derivation_kind: string;
    /**
     * @brief The count of the points of the derived series that read the source.
     */
    points: number;
}

/**
 * @brief The series that the last set of points of one derived series was made
 * from, as its stored lineage names them.
 */
export interface ListSeriesSourcesRequest {
    /**
     * @brief The address of the derived series. Each party holds its own series of
     * one address, and the read answers for the parties the caller can see.
     */
    oresmd_uri: string;
}

/**
 * @brief The sources of a series. A series that arrives has none: it is where
 * the trace ends in the store.
 */
export interface ListSeriesSourcesResponse {
    sources: SeriesSource[];
    /**
     * @brief The instant of the set of points the sources are read for: the last
     * one the lineage holds. None when the series has no lineage.
     */
    as_of: string | null;
    success: boolean;
    /**
     * @brief The reason a read was refused. Empty on success.
     */
    message: string;
}

export const subjects = {
    list_produced_objects_request: 'marketdata.v1.ops.list_produced_objects',
    list_series_sources_request: 'marketdata.v1.ops.list_series_sources',
} as const;
/**
 * Whether a message needs an established session first. An operation that
 * produces the session cannot present one, so a client reads this rather than
 * assuming every call carries a token.
 */
export const requiresSession = {
    list_produced_objects_request: true,
    list_series_sources_request: true,
} as const;
