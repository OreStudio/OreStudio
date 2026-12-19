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
import { Route } from 'react-router';
import { accessOf, renderRecords } from '../refdata/testSupport.js';
import { textOf } from '../textOf.js';
import { PartyDevice, partyDeviceKey } from './PartyDevice.js';

const PARTY = '11111111-1111-1111-1111-111111111111';

function card(permissionCodes: string[]): string {
    return renderRecords(
        '/',
        [],
        <Route path="/" element={<PartyDevice partyId={PARTY} />} />,
        (client) => {
            client.setQueryData(['my-access'], accessOf(permissionCodes));
            client.setQueryData(partyDeviceKey(PARTY), 'gpu_single');
        },
    );
}

describe('the device a party prices on', () => {
    it('offers the three devices and selects the one in force', () => {
        const html = card(['variability::system_settings:write']);

        expect(textOf(html)).toContain('CPU');
        expect(textOf(html)).toContain('GPU, double precision');
        expect(html).toMatch(/<option value="gpu_single" selected="">/);
        expect(html).not.toMatch(/<select[^>]* disabled=""/);
    });

    it('shows the device and does not offer the switch without the permission', () => {
        const html = card([]);

        expect(html).toMatch(/<option value="gpu_single" selected="">/);
        expect(html).toMatch(/<select[^>]* disabled=""/);
    });
});
