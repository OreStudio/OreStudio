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

import { QueryClient, QueryClientProvider } from '@tanstack/react-query';
import { renderToStaticMarkup } from 'react-dom/server';
import { MemoryRouter } from 'react-router';
import { describe, expect, it } from 'vitest';
import type { CurrencyCurveFamilies, CurveFamilyMember, PublishedCurveSet } from '../api/client.js';
import { TranslationProvider } from '../i18n/Provider.js';
import { CurveFamiliesPage } from './CurveFamiliesPage.js';
import {
    addableSources,
    familyGrid,
    memberStateOf,
    membersOf,
    tenorDays,
} from './curveFamilies.js';

const SOFR = 'a0000000-0000-0000-0000-000000000001';
const UNSECURED = 'a0000000-0000-0000-0000-000000000002';
const LIBOR_1M = 'a0000000-0000-0000-0000-000000000003';
const LIBOR_3M = 'a0000000-0000-0000-0000-000000000004';
const ORPHAN = 'a0000000-0000-0000-0000-000000000005';

function member(overrides: Partial<CurveFamilyMember>): CurveFamilyMember {
    return {
        config_id: '',
        name: '',
        curve_family_role: 'FUNDING',
        funding_basis_code: 'OIS',
        index_tenor: '',
        discount_config_id: '',
        output_series_id: '',
        level: 0,
        blocked_by: '',
        candidate_as_of: null,
        candidate_failure: '',
        published_as_of: null,
        published_at: null,
        ...overrides,
    };
}

const sofr = member({
    config_id: SOFR,
    name: 'USD-SOFR',
    output_series_id: 's-sofr',
    candidate_as_of: '2026-12-09T12:00:00Z',
    published_as_of: '2026-12-09T12:00:00Z',
    published_at: '2026-12-09T12:05:00Z',
});
const libor3m = member({
    config_id: LIBOR_3M,
    name: 'USD-LIBOR-3M',
    curve_family_role: 'PROJECTION',
    index_tenor: '3M',
    discount_config_id: SOFR,
    output_series_id: 's-3m',
    level: 1,
    candidate_as_of: '2026-12-09T12:00:00Z',
    candidate_failure: "no quote for pillar '2Y'",
});
const libor1m = member({
    config_id: LIBOR_1M,
    name: 'USD-LIBOR-1M',
    curve_family_role: 'PROJECTION',
    index_tenor: '1M',
    discount_config_id: SOFR,
    output_series_id: 's-1m',
    level: 1,
});
const unsecured = member({
    config_id: UNSECURED,
    name: 'USD-LIBOR-6M-UNSECURED',
    funding_basis_code: 'UNSECURED',
    index_tenor: '6M',
    output_series_id: 's-unsec',
});
const orphan = member({
    config_id: ORPHAN,
    name: 'USD-LIBOR-12M',
    curve_family_role: 'PROJECTION',
    index_tenor: '12M',
    discount_config_id: 'gone',
    level: null,
    blocked_by: 'USD-GONE',
});

const families: CurrencyCurveFamilies = {
    currency_code: 'USD',
    currencies: ['EUR', 'USD'],
    families: [
        {
            funding_basis_code: 'OIS',
            anchor_config_id: SOFR,
            anchor_name: 'USD-SOFR',
            member_count: 3,
        },
        {
            funding_basis_code: 'UNSECURED',
            anchor_config_id: UNSECURED,
            anchor_name: 'USD-LIBOR-6M-UNSECURED',
            member_count: 1,
        },
    ],
    members: [sofr, unsecured, libor1m, libor3m, orphan],
    edges: [
        { config_id: LIBOR_1M, input_config_id: SOFR },
        { config_id: LIBOR_3M, input_config_id: SOFR },
        { config_id: ORPHAN, input_config_id: 'gone' },
    ],
};

function set(points: readonly [string, string][]): PublishedCurveSet {
    return {
        points: points.map(([pillar, value]) => ({
            pillar,
            value,
            value_kind: 'discount',
            oresmd_uri: '',
            observation_datetime: '2026-12-09T12:00:00Z',
        })),
    } as unknown as PublishedCurveSet;
}

function draw(address: string, permissionCodes: readonly string[] = []): string {
    const client = new QueryClient();
    client.setQueryData(['my-access'], { roles: [{ permissionCodes }] });
    client.setQueryData(['curve-families', 'USD'], families);
    client.setQueryData(['curve-families', ''], {
        ...families,
        families: [],
        members: [],
        edges: [],
    });
    client.setQueryData(['curve-family-points', 's-sofr'], {
        sets: [
            set([
                ['1Y', '0.96'],
                ['3M', '0.99'],
            ]),
        ],
        publishedCount: 1,
    });
    return renderToStaticMarkup(
        <QueryClientProvider client={client}>
            <TranslationProvider>
                <MemoryRouter initialEntries={[address]}>
                    <CurveFamiliesPage />
                </MemoryRouter>
            </TranslationProvider>
        </QueryClientProvider>,
    );
}

describe('the curve family helpers', () => {
    it('orders tenors by their length, an overnight anchor first', () => {
        expect(['1Y', '', '3M', '1W', '10Y'].sort((a, b) => tenorDays(a) - tenorDays(b))).toEqual([
            '',
            '1W',
            '3M',
            '1Y',
            '10Y',
        ]);
    });

    it('lists a family as its anchor, then its projections by tenor', () => {
        expect(membersOf(families.members, SOFR).map((m) => m.name)).toEqual([
            'USD-SOFR',
            'USD-LIBOR-1M',
            'USD-LIBOR-3M',
        ]);
    });

    it('offers a family the projections it does not hold, and no anchor', () => {
        expect(addableSources(families.members, UNSECURED).map((m) => m.name)).toEqual([
            'USD-LIBOR-1M',
            'USD-LIBOR-3M',
            'USD-LIBOR-12M',
        ]);
        expect(addableSources(families.members, SOFR).map((m) => m.name)).toEqual([
            'USD-LIBOR-12M',
        ]);
    });

    it('names the state each member is in', () => {
        expect(memberStateOf(sofr)).toBe('published');
        expect(memberStateOf(libor3m)).toBe('failed');
        expect(memberStateOf(libor1m)).toBe('never');
        expect(memberStateOf(orphan)).toBe('blocked');
        expect(
            memberStateOf(
                member({
                    candidate_as_of: '2026-12-10T12:00:00Z',
                    published_as_of: '2026-12-09T12:00:00Z',
                }),
            ),
        ).toBe('candidate');
    });

    it('leaves a cell empty where a member publishes no point', () => {
        const grid = familyGrid([
            set([
                ['1Y', '0.96'],
                ['3M', '0.99'],
            ]),
            set([['3M', '0.98']]),
            undefined,
        ]);
        expect(grid.pillars).toEqual(['3M', '1Y']);
        expect(grid.cells).toEqual([
            ['0.99', '0.98', ''],
            ['0.96', '', ''],
        ]);
    });
});

describe('the curve families page', () => {
    it('asks for a currency before it shows a family', () => {
        const page = draw('/market-data/curve-families');
        expect(page).toContain('Choose a currency to see the families it holds.');
        expect(page).not.toContain('USD-SOFR');
    });

    it('lists one family per basis, the relations, and the first family’s members', () => {
        const page = draw('/market-data/curve-families?currency=USD');
        for (const text of ['OIS', 'UNSECURED', 'USD-LIBOR-6M-UNSECURED discounts itself.']) {
            expect(page).toContain(text);
        }
        expect(page).toContain('USD-LIBOR-1M → USD-SOFR');
        expect(page).toContain(
            'USD-LIBOR-12M cannot be built: it reads USD-GONE, which this currency does not hold.',
        );
        expect(page).toContain('no quote for pillar &#x27;2Y&#x27;');
        expect(page).toContain('0.960000');
        expect(page.indexOf('3M</th>')).toBeLessThan(page.indexOf('1Y</th>'));
    });

    it('shows the first family when the address names one the currency does not hold', () => {
        const page = draw('/market-data/curve-families?currency=USD&family=gone');
        const grid = page.slice(page.indexOf('Pillar'));
        expect(grid).toContain('USD-LIBOR-1M');
    });

    it('offers a build that publishes nothing', () => {
        const page = draw('/market-data/curve-families?currency=USD', [
            'marketdata::curve_bootstrap:compute',
        ]);
        expect(page).toContain('Build now');
        expect(page).toContain('Nothing is published.');
        expect(page).not.toMatch(/<button[^>]* disabled=""[^>]*>Build now/);
    });

    it('offers a removal only to a person who may retire a blueprint', () => {
        const without = draw('/market-data/curve-families?currency=USD');
        expect(without).not.toContain('>Remove<');
        expect(without).toMatch(/<button[^>]* disabled=""[^>]*>Build now/);
        const holder = draw('/market-data/curve-families?currency=USD', [
            'refdata::ir_curve_bootstrap_configs:delete',
        ]);
        expect(holder.match(/>Remove</g)).toHaveLength(3);
    });

    it('offers an add only to a person who may write and build a blueprint', () => {
        const writer = ['refdata::ir_curve_bootstrap_configs:write'];
        expect(draw('/market-data/curve-families?currency=USD', writer)).not.toContain(
            'Add a member',
        );
        expect(
            draw('/market-data/curve-families?currency=USD', [
                ...writer,
                'marketdata::curve_bootstrap:compute',
            ]),
        ).toContain('Add a member');
    });

    it('shows the family the address selects', () => {
        const page = draw(`/market-data/curve-families?currency=USD&family=${UNSECURED}`);
        const grid = page.slice(page.indexOf('Pillar'));
        expect(grid).toContain('USD-LIBOR-6M-UNSECURED');
        expect(grid).not.toContain('USD-LIBOR-1M');
    });
});
