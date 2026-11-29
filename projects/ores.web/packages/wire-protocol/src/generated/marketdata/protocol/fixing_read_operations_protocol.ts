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
import type { Result } from '../../../utility/protocol.js';

/**
 * @brief Asks for the latest fixing of an item on or before a date.
 */
export interface GetFixingRequest {
    /**
     * @brief The fixing's oresmd URI, which names the ORE index.
     */
    item: string;
    /**
     * @brief The provider to read, or empty for the one provider that carries the item.
     *
     * Two providers can deliver one ORE index, the ECB rate from the ECB itself and from
     * a vendor. An item that more than one provider carries is refused as ambiguous
     * unless the request names one.
     */
    provider_code: string;
    /**
     * @brief Whose fixing to read, or empty for the parties the caller can see.
     *
     * A fixing is entitled by party, so a read that names none reads across every
     * party the session sees, and a session that sees none is refused. A service
     * holds no party of its own and names the party whose data it needs, which is
     * the party of the record it works for; a session that sees parties narrows to
     * the one it names and is refused when it cannot see it.
     */
    party_id: string;
    /**
     * @brief The last date the fixing may fall on.
     */
    on_or_before: string;
}

export interface GetFixingResponse {
    /**
     * @brief How the call ended: a session with no party and an item that names the
     * series of more than one party are refused here.
     */
    result: Result;
    /**
     * @brief The provider that published the item.
     */
    provider_code: string;
    /**
     * @brief The scheme of the vendor id, or empty when no mapping names the item.
     */
    vendor_scheme: string;
    /**
     * @brief The provider's own id of the item, or empty when no mapping names it.
     */
    vendor_id: string;
    /**
     * @brief The date of the fixing, which is the publisher's own time for a daily
     * fixing; absent when the item has no fixing on or before the date.
     */
    fixing_date: string | null;
    /**
     * @brief The value as stored, in decimal text.
     */
    value: string;
    /**
     * @brief The source the fixing came through.
     */
    source: string;
    /**
     * @brief When the service stored the fixing.
     */
    received_at: string | null;
}

/**
 * @brief Asks for every fixing of an item in the days up to a date.
 */
export interface GetFixingWindowRequest {
    /**
     * @brief The fixing's oresmd URI, which names the ORE index.
     */
    item: string;
    /**
     * @brief The provider to read, or empty for the one provider that carries the item.
     *
     * Two providers can deliver one ORE index, the ECB rate from the ECB itself and from
     * a vendor. An item that more than one provider carries is refused as ambiguous
     * unless the request names one.
     */
    provider_code: string;
    /**
     * @brief Whose fixings to read, or empty for the parties the caller can see.
     *
     * A fixing is entitled by party, so a read that names none reads across every
     * party the session sees, and a session that sees none is refused. A service
     * holds no party of its own and names the party whose data it needs, which is
     * the party of the record it works for; a session that sees parties narrows to
     * the one it names and is refused when it cannot see it.
     */
    party_id: string;
    /**
     * @brief The last date of the window, included.
     */
    to: string;
    /**
     * @brief How many calendar days the window spans, ending on the last date.
     */
    days: number;
}

export interface GetFixingWindowResponse {
    /**
     * @brief How the call ended: a session with no party, an ambiguous item, and a
     * window that is empty or over the ceiling are refused here.
     */
    result: Result;
    /**
     * @brief The provider that published the item.
     */
    provider_code: string;
    /**
     * @brief The scheme of the vendor id, or empty when no mapping names the item.
     */
    vendor_scheme: string;
    /**
     * @brief The provider's own id of the item, or empty when no mapping names it.
     */
    vendor_id: string;
    /**
     * @brief How many calendar days the window spans.
     */
    days: number;
    /**
     * @brief How many of those days hold a fixing; the days without one are skipped.
     */
    used: number;
    /**
     * @brief The date of each fixing, oldest first.
     */
    dates: string[];
    /**
     * @brief The value of each fixing, in decimal text.
     */
    values: string[];
    /**
     * @brief The source of each fixing.
     */
    sources: string[];
    /**
     * @brief When the service stored each fixing.
     */
    received_at: string[];
}

/**
 * @brief Asks for a pair's daily levels over a window of days, composed from the
 * fixings a party holds.
 *
 * The caller names the pair, not the fixings: the service chooses the source that
 * quotes both currencies, reads its fixings and composes the pair through that
 * source's own base, so a rate never mixes two publishers.
 */
export interface GetPairLevelsRequest {
    /**
     * @brief Whose fixings to compose the pair from.
     */
    party_id: string;
    /**
     * @brief The currency the level prices: one unit of it is the level in the quote.
     */
    base_currency_code: string;
    /**
     * @brief The currency the level is stated in.
     */
    quote_currency_code: string;
    /**
     * @brief The last date of the window, included.
     */
    to: string;
    /**
     * @brief How many calendar days the window spans, ending on the last date.
     */
    days: number;
}

export interface GetPairLevelsResponse {
    /**
     * @brief How the call ended: a pair no source of the party can express is refused
     * here, by name, as is a window the fixings read refuses.
     */
    result: Result;
    /**
     * @brief The provider whose fixings the pair was composed from.
     */
    provider_code: string;
    /**
     * @brief The base that provider quotes every currency against, which the pair
     * composes through.
     */
    pivot_currency_code: string;
    /**
     * @brief Each day the pair could be read on, oldest first: a day the provider did
     * not fix both currencies is left out.
     */
    dates: string[];
    /**
     * @brief The pair's level on each of those days.
     */
    levels: number[];
}

/**
 * @brief Asks for the coverage of a set of series in one read: the first and the
 * last date each one holds and how many values it carries.
 *
 * The set is the batch. A caller that holds thousands of series sends them in
 * batches it can afford rather than asking for one series at a time: the
 * aggregate is the database's, and a set costs one plan whatever its size.
 */
export interface GetFixingCoverageRequest {
    /**
     * @brief The series to read, in one batch.
     */
    series_ids: string[];
}

export interface GetFixingCoverageResponse {
    /**
     * @brief How the call ended: a batch over the ceiling, or a set the caller may
     * not see, is refused here.
     */
    result: Result;
    /**
     * @brief The series that hold at least one value, ordered by id.
     */
    series_ids: string[];
    /**
     * @brief The earliest date each of those series holds, in the same order.
     */
    first_dates: string[];
    /**
     * @brief The latest date each of those series holds, in the same order.
     */
    last_dates: string[];
    /**
     * @brief How many values each of those series holds, in the same order.
     */
    counts: number[];
}

/**
 * @brief One fixing series as a screen lists it: what it fixes, where the value
 * came from, and the value it holds now.
 */
export interface FixingSeriesSummary {
    /**
     * @brief The series' own id, as text.
     */
    series_id: string;
    /**
     * @brief The series' address, which the series page it opens reads.
     */
    oresmd_uri: string;
    /**
     * @brief The address's scheme host, =fx= or =ir=.
     */
    asset_class: string;
    /**
     * @brief What the series fixes, in the words a screen shows: a pair such as
     * =EUR/USD=, or an index such as =USD SOFR 1M=.
     */
    index_label: string;
    /**
     * @brief Where the values came from, as the fixings state it: the source of the
     * observation, or the generator that computed it. Empty for a series that holds
     * no value.
     */
    source: string;
    /**
     * @brief The provider the series belongs to, by the code a store and a URL use.
     */
    provider_code: string;
    /**
     * @brief The administrator's own name, which is what a screen shows: "WM/Reuters
     * FX Benchmarks" rather than =wmr=. Empty for a provider the catalogue does not
     * hold.
     */
    provider_name: string;
    /**
     * @brief The value of the latest day, as decimal text. Empty for a series that
     * holds no value.
     */
    latest_value: string;
    /**
     * @brief The latest day the series holds, or nothing for one that holds none.
     */
    latest_date: string | null;
    /**
     * @brief How many days the series holds, which is zero for one that holds none.
     */
    days: number;
    /**
     * @brief How the value was made, which is OBSERVED for one a source stated and
     * the derivation's own name for one the run computed.
     */
    derivation_kind: string;
}

/**
 * @brief Asks for every fixing series the store holds, as a screen lists them.
 *
 * The summary is the database's, one aggregate over the series and their
 * fixings: reading the fixings of every series to count them would carry
 * hundreds of thousands of rows to a screen that shows a line each.
 */
export interface ListFixingSeriesSummariesRequest {
    /**
     * @brief The asset class to list, or empty for every one.
     */
    asset_class: string;
    /**
     * @brief The currency to list, or empty for every one. An FX series is listed
     * under either of its currencies.
     */
    currency: string;
    /**
     * @brief The source to list, or empty for every one.
     */
    source: string;
}

/**
 * @brief One summary for every series the filters admit, ordered by address.
 */
export interface ListFixingSeriesSummariesResponse {
    /**
     * @brief Whether the series were read.
     */
    result: Result;
    /**
     * @brief The summaries, ordered by address. A series that holds no value is one
     * of them, with a count of zero.
     */
    series: FixingSeriesSummary[];
}

export const subjects = {
    get_fixing_request: 'marketdata.v1.ops.get_fixing',
    get_fixing_window_request: 'marketdata.v1.ops.get_fixing_window',
    get_pair_levels_request: 'marketdata.v1.ops.get_pair_levels',
    get_fixing_coverage_request: 'marketdata.v1.ops.get_fixing_coverage',
    list_fixing_series_summaries_request: 'marketdata.v1.ops.list_fixing_series_summaries',
} as const;
/**
 * Whether a message needs an established session first. An operation that
 * produces the session cannot present one, so a client reads this rather than
 * assuming every call carries a token.
 */
export const requiresSession = {
    get_fixing_request: true,
    get_fixing_window_request: true,
    get_pair_levels_request: true,
    get_fixing_coverage_request: true,
    list_fixing_series_summaries_request: true,
} as const;
