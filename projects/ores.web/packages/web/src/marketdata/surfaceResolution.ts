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
 *
 */

import type { ListedSeries } from '@ores/contracts';

/**
 * The words the surface resolution screen shows for a quote's address and an
 * error.
 *
 * An oresmd address states a swaption quote's expiry, term and strike level in
 * its query, so the screen names the point by those three rather than by the
 * whole address. An address the screen cannot read is shown as it is.
 */

/**
 * The expiry, term and level an oresmd address names, such as "10Y×2Y −1", or
 * the cell and parameter a pin names, such as "10Y×2Y rho".
 */
export function pointLabelOf(address: string): string {
    const query = address.indexOf('?');
    if (query < 0 && !address.includes('parameter=')) {
        return address;
    }
    const fields = new URLSearchParams(address.slice(query + 1));
    const expiry = fields.get('expiry');
    const term = fields.get('term');
    if (expiry === null || term === null) {
        return address;
    }
    const parameter = fields.get('parameter');
    if (parameter !== null) {
        return `${expiry}×${term} ${parameter}`;
    }
    const level = fields.get('dimension') === 'ATM' ? 'ATM' : (fields.get('strike_level') ?? '');
    const signed = /^\d/.test(level) && level !== '0' ? `+${level}` : level;
    return `${expiry}×${term} ${signed}`.trim();
}

/** A volatility error in basis points, to two places. */
export function toBasisPoints(volatility: number): string {
    return (volatility * 10000).toFixed(2);
}

/**
 * The oresmd address of a point of a swaption surface: the output series' address
 * as a quote, with the point's expiry, term and strike level. The service reads
 * the address back and refuses one off the surface, so a wrong address is never
 * stored. A surface of another instrument has no such address here, and the
 * answer is empty.
 */
export function markedAddressOf(
    outputSeries: string,
    expiry: string,
    term: string,
    level: string,
): string {
    if (!outputSeries.includes('type=series') || !outputSeries.includes('instrument=swaption')) {
        return '';
    }
    const point =
        level === 'ATM'
            ? 'dimension=ATM'
            : `dimension=Smile&strike_level=${level.replace(/^\+/, '')}`;
    return `${outputSeries.replace('type=series', 'type=quote')}&expiry=${expiry}&term=${term}&${point}`;
}

/** The strike levels of a candidate's grid, in the order the grid states them. */
export function levelsOf(grid: readonly { readonly strike_level: string }[]): readonly string[] {
    return [...new Set(grid.map((point) => point.strike_level))];
}

/** The cell an oresmd address names, such as "10Y×2Y", or empty when it names none. */
export function cellOf(address: string): string {
    const query = address.indexOf('?');
    if (query < 0) {
        return '';
    }
    const fields = new URLSearchParams(address.slice(query + 1));
    const expiry = fields.get('expiry');
    const term = fields.get('term');
    return expiry === null || term === null ? '' : `${expiry}×${term}`;
}

/** The parameters of a cell's smile a pin can keep. */
export const PIN_PARAMETERS = ['rho', 'psi'] as const;

export type PinParameter = (typeof PIN_PARAMETERS)[number];

/** What a pin names: a cell of the grid and a parameter of its smile. */
export function pinTargetOf(expiry: string, term: string, parameter: PinParameter): string {
    return `expiry=${expiry}&term=${term}&parameter=${parameter}`;
}

/** The parts of a series' identity that say what it quotes, whoever provides it. */
function quotedOf(series: ListedSeries): string {
    const identity = series.series_identity;
    const fields = identity.fields
        .map((field) => `${field.name}=${field.text}`)
        .sort()
        .join('&');
    return [
        identity.asset,
        identity.scope,
        identity.instrument_type,
        identity.quote_type,
        identity.party_id,
        fields,
    ].join('|');
}

/**
 * The series a surface can calibrate from in place of its source: those that
 * quote what the source quotes, under another provider.
 */
export function alternativeSourcesOf(
    listed: readonly ListedSeries[],
    sourceSeriesId: string,
): { readonly source: ListedSeries | undefined; readonly others: readonly ListedSeries[] } {
    const same = (id: string): boolean => id.toLowerCase() === sourceSeriesId.toLowerCase();
    const source = listed.find((series) => same(series.series_id));
    if (source === undefined) {
        return { source, others: [] };
    }
    const quoted = quotedOf(source);
    return {
        source,
        others: listed.filter(
            (series) =>
                !same(series.series_id) &&
                series.series_identity.provider_code !== source.series_identity.provider_code &&
                quotedOf(series) === quoted,
        ),
    };
}
