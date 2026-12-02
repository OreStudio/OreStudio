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

import { describe, expect, it } from 'vitest';
import { matchesFilter } from './filter.js';

/**
 * The filter both publish screens narrow by: the code a person half remembers, in
 * whatever case they type it, against every field the row states.
 */
describe('the filter a publish screen narrows by', () => {
    const row = [
        'refdata.conventions',
        'Conventions',
        'conventions',
        'refdata.v1.ops.publish_conventions_from_dq',
    ];

    it('answers every row when nothing is typed', () => {
        expect(matchesFilter(row, '')).toBe(true);
        expect(matchesFilter(row, '   ')).toBe(true);
    });

    it('matches a code, whatever case it is typed in', () => {
        expect(matchesFilter(row, 'refdata.conv')).toBe(true);
        expect(matchesFilter(row, 'REFDATA.CONV')).toBe(true);
        expect(matchesFilter(row, '  conventions  ')).toBe(true);
    });

    it('matches any field the row states, not only its code', () => {
        expect(matchesFilter(row, 'publish_conventions_from_dq')).toBe(true);
    });

    it('keeps out a row that states nothing the filter asks for', () => {
        expect(matchesFilter(row, 'currencies')).toBe(false);
    });
});
