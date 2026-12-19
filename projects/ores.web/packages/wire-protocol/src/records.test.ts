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

import { describe, expect, it } from 'vitest';
import { REFDATA_RECORDS, type RecordResource } from './records.js';

/** The component a resource's subjects name. */
function componentOf(entry: RecordResource): string {
    return entry.subjects.list.split('.')[0] ?? '';
}

function resource(key: string): RecordResource {
    const found = REFDATA_RECORDS.find((entry) => entry.key === key);
    if (found === undefined) {
        throw new Error(`No resource ${key}`);
    }
    return found;
}

describe('the record registry', () => {
    it('names each resource once, each with the subjects of one component', () => {
        const keys = REFDATA_RECORDS.map((entry) => entry.key);
        expect(new Set(keys).size).toBe(keys.length);
        for (const entry of REFDATA_RECORDS) {
            const component = componentOf(entry);
            expect(['refdata', 'marketdata']).toContain(component);
            for (const subject of Object.values(entry.subjects)) {
                expect(subject.startsWith(`${component}.v1.`)).toBe(true);
            }
        }
    });

    it('serves the identity shapes from market data, and every other resource from refdata', () => {
        expect(
            REFDATA_RECORDS.filter((entry) => componentOf(entry) === 'marketdata').map(
                (entry) => entry.key,
            ),
        ).toEqual(['series-identity-shapes', 'series-identity-shape-entries']);
    });

    it('reads every junction by its parent, and keeps no versions only for a junction', () => {
        const junctions = REFDATA_RECORDS.filter((entry) => !entry.versioned).map(
            (entry) => entry.key,
        );
        expect(junctions.sort()).toEqual([
            'book-product-types',
            'business-unit-product-types',
            'currency-calendars',
            'currency-countries',
            'currency-memberships',
            'pair-calendars',
            'party-counterparties',
            'party-countries',
            'party-currencies',
            'party-product-types',
        ]);
        for (const key of junctions) {
            expect(resource(key).listBy).toBeDefined();
        }
    });

    it('reads the parts of a calendar by the calendar', () => {
        for (const key of ['calendar-rules', 'calendar-exceptions', 'calendar-events']) {
            expect(resource(key)).toMatchObject({
                listBy: 'calendar_code',
                keyFields: ['id'],
                versioned: true,
            });
        }
    });
});
