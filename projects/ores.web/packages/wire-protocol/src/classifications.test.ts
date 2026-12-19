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
import { CLASSIFICATION_LISTS } from './classifications.js';

describe('the classification catalogue', () => {
    it('names 29 lists, each once', () => {
        const keys = CLASSIFICATION_LISTS.map((entry) => entry.key);
        expect(keys).toHaveLength(29);
        expect(new Set(keys).size).toBe(29);
    });

    it('marks exactly the ORE spellings read-only', () => {
        const readOnly = CLASSIFICATION_LISTS.filter((entry) => !entry.editable)
            .map((entry) => entry.key)
            .sort();
        expect(readOnly).toEqual([
            'business-day-convention-type',
            'calendar-name',
            'day-counter',
            'floating-index-type',
            'leg-type',
        ]);
    });

    it('gives every list a refdata subject for each verb', () => {
        for (const entry of CLASSIFICATION_LISTS) {
            expect(entry.entityType).toMatch(/^ores\.refdata\./);
            for (const subject of Object.values(entry.subjects)) {
                expect(subject).toMatch(/^refdata\.v1\./);
            }
        }
    });
});
