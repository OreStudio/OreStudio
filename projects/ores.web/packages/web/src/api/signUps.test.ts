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
import { decisionRefusal } from './signUps.js';

const PARTY = '8808dcc0-1fa8-4b1d-9851-924084188017';
const REASON = 'access.new_joiner';

describe('what the screen will not send', () => {
    it('says so when an approval names no party', () => {
        expect(
            decisionRefusal({ approve: true, partyIds: [], reasonCode: REASON, note: 'Reviewed.' }),
        ).toBe('no_party');
    });

    it('sends an approval that names a party and a reason', () => {
        expect(
            decisionRefusal({
                approve: true,
                partyIds: [PARTY],
                reasonCode: REASON,
                note: 'Reviewed.',
            }),
        ).toBeUndefined();
    });

    it('says so when either answer names no reason', () => {
        expect(
            decisionRefusal({
                approve: true,
                partyIds: [PARTY],
                reasonCode: '',
                note: 'Reviewed.',
            }),
        ).toBe('no_reason');
        expect(
            decisionRefusal({ approve: false, partyIds: [], reasonCode: ' ', note: 'Reviewed.' }),
        ).toBe('no_reason');
    });

    it('says so when either answer carries no note', () => {
        expect(
            decisionRefusal({ approve: false, partyIds: [], reasonCode: REASON, note: '   ' }),
        ).toBe('no_note');
        expect(
            decisionRefusal({ approve: true, partyIds: [PARTY], reasonCode: REASON, note: '' }),
        ).toBe('no_note');
    });

    it('sends a refusal that names no party, because a refusal assigns nothing', () => {
        expect(
            decisionRefusal({
                approve: false,
                partyIds: [],
                reasonCode: REASON,
                note: 'Not our domain.',
            }),
        ).toBeUndefined();
    });
});
