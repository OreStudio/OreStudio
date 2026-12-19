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

import type { ReactNode } from 'react';
import { describe, expect, it } from 'vitest';
import { Route } from 'react-router';
import { accessOf, renderRecords } from '../refdata/testSupport.js';
import { GridPage } from '../operations/GridPage.js';
import { textOf } from '../textOf.js';
import { SYSTEM_DEVICE_KEY, SystemDevice } from './SystemDevice.js';

function card(permissionCodes: string[], screen: ReactNode = <SystemDevice />): string {
    return renderRecords('/', [], <Route path="/" element={screen} />, (client) => {
        client.setQueryData(['my-access'], accessOf(permissionCodes));
        client.setQueryData(SYSTEM_DEVICE_KEY, 'gpu_single');
    });
}

describe('the device every report prices on', () => {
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

    it('is on the grid screen of an operator before the grid has loaded', () => {
        const html = card([], <GridPage mode="system-administration" />);

        expect(html).toContain('What reports price on');
        expect(html).toContain('Loading');
    });

    it('is not on the grid screen of a tenant', () => {
        expect(card([], <GridPage mode="application" />)).not.toContain('What reports price on');
    });
});
