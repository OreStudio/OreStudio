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

import { afterEach, describe, expect, it, vi } from 'vitest';
import { api } from '../api/client.js';
import { FIRST_PAGE } from '../refdata/RecordList.js';
import { PARTY_FILTER_ID } from '../refdata/partyScope.js';
import { sourceOf as fxSourceOf } from './PublishedSurfacesPage.js';
import { sourceOf as irSourceOf } from './PublishedIrSurfacesPage.js';

/**
 * The published surface lists read the surfaces of the party the party filter
 * names, which opens on the party the account works in, and the health of that
 * party's objects only. The server is asked for the party: a list that filtered
 * after paging would count the wrong rows.
 */

const PARTY = '3f1e2d4c-0000-4000-8000-000000000010';
const t = (key: string): string => key;

afterEach(() => {
    vi.restoreAllMocks();
});

function stubReads() {
    const produced = vi
        .spyOn(api, 'producedObjects')
        .mockRejectedValue(new Error('the health is not read in this test'));
    const fx = vi.spyOn(api, 'publishedSurfaces').mockResolvedValue({ surfaces: [], total: 0 });
    const ir = vi.spyOn(api, 'publishedIrSurfaces').mockResolvedValue({ surfaces: [], total: 0 });
    return { produced, fx, ir };
}

describe('the published surface lists', () => {
    it('ask for the FX surfaces and their health of the party the filter names', async () => {
        const reads = stubReads();
        await fxSourceOf(t, undefined).read({
            ...FIRST_PAGE,
            filters: { [PARTY_FILTER_ID]: PARTY },
        });

        expect(reads.fx).toHaveBeenCalledWith(expect.objectContaining({ partyId: PARTY }));
        expect(reads.produced).toHaveBeenCalledWith(expect.objectContaining({ partyId: PARTY }));
    });

    it('ask for the interest rate surfaces and their health of the party the filter names', async () => {
        const reads = stubReads();
        await irSourceOf(t, undefined).read({
            ...FIRST_PAGE,
            filters: { [PARTY_FILTER_ID]: PARTY },
        });

        expect(reads.ir).toHaveBeenCalledWith(expect.objectContaining({ partyId: PARTY }));
        expect(reads.produced).toHaveBeenCalledWith(expect.objectContaining({ partyId: PARTY }));
    });

    it('name no party when the filter asks for every party', async () => {
        const reads = stubReads();
        await fxSourceOf(t, undefined).read({
            ...FIRST_PAGE,
            filters: { [PARTY_FILTER_ID]: 'all' },
        });

        expect(reads.fx.mock.calls[0]?.[0]).not.toHaveProperty('partyId');
    });

    it('offer the party filter when the account works in several parties', () => {
        const filter = {
            kind: 'choice' as const,
            id: PARTY_FILTER_ID,
            label: 'Party',
            all: 'All parties',
            allValue: 'all',
            defaultValue: PARTY,
            choices: [{ value: PARTY, label: 'Acme' }],
        };

        expect(fxSourceOf(t, filter).filters?.[0]).toBe(filter);
        expect(irSourceOf(t, filter).filters?.[0]).toBe(filter);
    });
});
