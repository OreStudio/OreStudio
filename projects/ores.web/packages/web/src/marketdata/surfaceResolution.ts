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

/**
 * The words the surface resolution screen shows for a quote's address and an
 * error.
 *
 * An oresmd address states a swaption quote's expiry, term and strike level in
 * its query, so the screen names the point by those three rather than by the
 * whole address. An address the screen cannot read is shown as it is.
 */

/** The expiry, term and level an oresmd address names, such as "10Y×2Y −1". */
export function pointLabelOf(address: string): string {
    const query = address.indexOf('?');
    if (query < 0) {
        return address;
    }
    const fields = new URLSearchParams(address.slice(query + 1));
    const expiry = fields.get('expiry');
    const term = fields.get('term');
    if (expiry === null || term === null) {
        return address;
    }
    const level = fields.get('dimension') === 'ATM' ? 'ATM' : (fields.get('strike_level') ?? '');
    const signed = /^\d/.test(level) && level !== '0' ? `+${level}` : level;
    return `${expiry}×${term} ${signed}`.trim();
}

/** A volatility error in basis points, to two places. */
export function toBasisPoints(volatility: number): string {
    return (volatility * 10000).toFixed(2);
}
