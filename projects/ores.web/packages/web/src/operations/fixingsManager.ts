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

import type { PartyFixing } from '../api/client.js';

/**
 * What the fixings manager works out from the rows the server answers.
 *
 * The state of a fixing is the server's word. The screen only groups those
 * words for its filter, counts what waits, and decides which act a row offers,
 * so every rule here is one a test can read without a page.
 */

/** The three groups the state filter offers. */
export type FixingGroup = 'waiting' | 'in_force' | 'ended';

/**
 * The group a fixing belongs to.
 *
 * A request that waits or is held is not in force. Everything that is neither
 * waiting nor in force has ended: overridden, out of force, or closed without
 * ever coming into force.
 */
export function groupOf(fixing: PartyFixing): FixingGroup {
    if (fixing.state === 'waiting' || fixing.state === 'held') {
        return 'waiting';
    }
    return fixing.state === 'in_force' ? 'in_force' : 'ended';
}

/** Whether a withdrawal of the fixing waits on a second person. */
export function withdrawalWaits(fixing: PartyFixing): boolean {
    return fixing.withdrawal.state === 'waiting' || fixing.withdrawal.state === 'held';
}

/**
 * Whether the row offers the withdrawal.
 *
 * Only a fixing in force can leave force, and one withdrawal at a time may
 * wait: the server refuses a second, so the screen does not offer it.
 */
export function canWithdraw(fixing: PartyFixing): boolean {
    return fixing.state === 'in_force' && !withdrawalWaits(fixing);
}

/**
 * Whether a rule approved the fixing without a person.
 *
 * Such a fixing is in force and no second person read it, so the row says so
 * rather than reading like one somebody authorised.
 */
export function approvedByPolicy(fixing: PartyFixing): boolean {
    return fixing.auto_approval_code !== '' && groupOf(fixing) !== 'waiting';
}

/** The asset class an address names: the part between the scheme and the next slash. */
export function assetClassOf(uri: string): string {
    const scheme = 'oresmd://';
    if (!uri.startsWith(scheme)) {
        return '';
    }
    return uri.slice(scheme.length).split('/')[0] ?? '';
}

/** A class as a person reads it: a short code in capitals, a word with its first letter raised. */
export function assetClassName(code: string): string {
    if (code.length <= 3) {
        return code.toUpperCase();
    }
    return code.charAt(0).toUpperCase() + code.slice(1).replaceAll('_', ' ');
}

/**
 * Every asset class the screen offers, in order.
 *
 * The screen names no class itself. It offers each class the party's fixings
 * and the platform's series hold, so a class the platform gains needs no change
 * here.
 */
export function assetClassesOf(
    fixings: readonly PartyFixing[],
    seriesUris: readonly string[],
): readonly string[] {
    const found = new Set<string>();
    for (const fixing of fixings) {
        found.add(fixing.asset_class);
    }
    for (const uri of seriesUris) {
        found.add(assetClassOf(uri));
    }
    found.delete('');
    return [...found].sort();
}

/**
 * How many requests wait on a second person, per asset class.
 *
 * A statement that waits and a withdrawal that waits are each one request, so
 * a fixing in force whose withdrawal waits counts once.
 */
export function waitingByClass(fixings: readonly PartyFixing[]): ReadonlyMap<string, number> {
    const counts = new Map<string, number>();
    for (const fixing of fixings) {
        if (groupOf(fixing) === 'waiting' || withdrawalWaits(fixing)) {
            counts.set(fixing.asset_class, (counts.get(fixing.asset_class) ?? 0) + 1);
        }
    }
    return counts;
}

/** The rows a filter leaves: one group or every one, and the text a person typed. */
export function filtered(
    fixings: readonly PartyFixing[],
    group: FixingGroup | 'all',
    find: string,
    labelOf: (uri: string) => string,
): readonly PartyFixing[] {
    const needle = find.trim().toLowerCase();
    return fixings.filter((fixing) => {
        if (group !== 'all' && groupOf(fixing) !== group) {
            return false;
        }
        if (needle === '') {
            return true;
        }
        return [labelOf(fixing.oresmd_uri), fixing.oresmd_uri, fixing.stated_by, fixing.fixing_date]
            .join(' ')
            .toLowerCase()
            .includes(needle);
    });
}

/** Whether the text is a decimal number the server will take, such as 0.0425. */
export function isDecimal(text: string): boolean {
    return /^-?\d+(\.\d+)?$/.test(text.trim());
}
