/* -*- mode: typescript; tab-width: 4; indent-tabs-mode: nil -*-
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
 * FOR A PARTICULAR PURPOSE. See the GNU General Public License for more details.
 *
 * You should have received a copy of the GNU General Public License along with
 * this program; if not, write to the Free Software Foundation, Inc., 51 Franklin
 * Street, Fifth Floor, Boston, MA 02110-1301, USA.
 *
 */

import { describe, expect, it } from 'vitest';
import { QueryClient, QueryClientProvider } from '@tanstack/react-query';
import { renderToStaticMarkup } from 'react-dom/server';
import { MemoryRouter } from 'react-router';
import type { ReactNode } from 'react';
import type { ProducedHealth, ProducedObject, ProducedObjects } from '../api/client.js';
import { TranslationProvider } from '../i18n/Provider.js';
import {
    BuildingTab,
    DashboardTab,
    MadeFromTab,
    measureNumber,
    namedObjectKey,
    partyObjectsKey,
    useProducedObject,
} from './objectTabs.js';

function object(name: string, health: ProducedHealth, own = health): ProducedObject {
    return {
        kind: 'curve',
        assetClass: 'rates',
        name,
        subjectId: `subject-${name}`,
        publishId: `set-${name}`,
        partyId: 'party',
        party: 'ACMCOR',
        asOf: '2026-12-07T00:00:00Z',
        builtAt: '2026-12-07T09:00:00Z',
        health,
        ownHealth: own,
        measures: [],
        inputs: [],
        inherited: [],
        messages: [],
    };
}

function answer(objects: readonly ProducedObject[]): ProducedObjects {
    return { objects, total: objects.length, healthCounts: [], measureCounts: [], lacks: [] };
}

const funding = object('TRY-TLREF', 'amber');

const ladder: ProducedObject = {
    ...object('EUR/TRY', 'amber', 'green'),
    kind: 'fx_forward',
    assetClass: 'fx',
    measures: [
        {
            code: 'input_age_oldest',
            value: 12.25,
            limit: 30,
            sense: 'at_most',
            unit: 'min',
            grade: 'green',
            where: [],
        },
        {
            code: 'pillars_quoted',
            value: 0.857142857,
            limit: 1,
            sense: 'at_least',
            unit: '',
            grade: 'amber',
            where: ['6M', '1Y'],
        },
    ],
    inputs: [
        {
            kind: 'curve',
            subjectId: funding.subjectId,
            partyId: 'party',
            name: 'TRY-TLREF',
            inUse: true,
        },
        { kind: 'curve', subjectId: 'gone', partyId: 'party', name: 'EUR-ESTR', inUse: false },
    ],
    inherited: [
        {
            source: {
                kind: 'curve',
                subjectId: funding.subjectId,
                partyId: 'party',
                name: 'TRY-TLREF',
                inUse: true,
            },
            measure: 'forward_jump_worst',
            grade: 'amber',
            chain: [],
        },
    ],
};

type Tab = 'dashboard' | 'building' | 'madeFrom';
type Seed = readonly ProducedObject[] | Error | 'pending';

/** A tab of the page of the ladder, over the read of its name. */
function Page({ tab }: { readonly tab: Tab }): ReactNode {
    const found = useProducedObject(
        'fx_forward',
        'EUR/TRY',
        (one) => one.publishId === ladder.publishId,
    );
    if (tab === 'dashboard') return <DashboardTab found={found} />;
    if (tab === 'building') return <BuildingTab found={found} />;
    return <MadeFromTab found={found} />;
}

function draw(tab: Tab, named: Seed, party: Seed = 'pending', matched?: number): string {
    const queries = new QueryClient({
        defaultOptions: { queries: { retry: false, retryOnMount: false } },
    });
    const seed = (key: readonly string[], state: Seed, total?: number): void => {
        if (state === 'pending') return;
        if (state instanceof Error) {
            queries
                .getQueryCache()
                .build(queries, { queryKey: key })
                .setState({ status: 'error', error: state, fetchStatus: 'idle' });
        } else {
            queries.setQueryData(key, { ...answer(state), total: total ?? state.length });
        }
    };
    seed(namedObjectKey('fx_forward', 'EUR/TRY'), named, matched);
    seed(partyObjectsKey('party'), party);
    return renderToStaticMarkup(
        <QueryClientProvider client={queries}>
            <TranslationProvider>
                <MemoryRouter>
                    <Page tab={tab} />
                </MemoryRouter>
            </TranslationProvider>
        </QueryClientProvider>,
    );
}

describe('the Dashboard of a produced object', () => {
    it('states the effective health and the own health, each by its name', () => {
        const page = draw('dashboard', [ladder]);

        expect(page).toMatch(/Effective health<\/dt><dd[^>]*><span[^>]*>Amber/);
        expect(page).toMatch(/Own health<\/dt><dd[^>]*><span[^>]*>Green/);
    });

    it('draws one tile for each measure: its value, its limit, its grade and where it fails', () => {
        const page = draw('dashboard', [ladder]);

        expect(page).toContain('Age of the oldest input');
        expect(page).toContain('12.25 min');
        expect(page).toContain('Limit: at most 30 min');
        expect(page).toContain('Pillars with a quote');
        expect(page).toContain('0.857143');
        expect(page).toContain('Limit: at least 1');
        expect(page).toContain('Where: 6M, 1Y');
    });

    it('links each inherited fault to the page of its source', () => {
        const page = draw('dashboard', [ladder]);

        expect(page).toContain('Worst jump of the forward rate');
        expect(page).toContain('href="/market-data/published-curves/TRY-TLREF?party=ACMCOR"');
    });

    it('says so when the object states no measure and inherits no fault', () => {
        const page = draw('dashboard', [{ ...ladder, measures: [], inherited: [] }]);

        expect(page).toContain('This object states no measure.');
        expect(page).toContain('This object inherits no fault.');
    });

    it('states the set of the page and not the set of another party', () => {
        const other = { ...object('EUR/TRY', 'red'), publishId: 'another' };
        const page = draw('dashboard', [other, ladder]);

        expect(page).not.toContain('Red');
    });

    it('says the search was cut when more objects match the name than the read answers', () => {
        const other = { ...object('EUR/TRY', 'red'), publishId: 'another' };
        const page = draw('dashboard', [other], 'pending', 80);

        expect(page).toContain('1 of the 80');
        expect(page).not.toContain('This set is not in use');
    });

    it('says the set is not in use, waits, or states the failure of the read', () => {
        expect(draw('dashboard', [])).toContain('This set is not in use');
        expect(draw('dashboard', 'pending')).toContain('Loading');
        expect(draw('dashboard', new Error('forbidden'))).toContain('forbidden');
    });
});

describe('the Building it tab', () => {
    it('states the measures that give the state its reason, and whose each is', () => {
        const page = draw('building', [ladder]);

        expect(page).toContain('Pillars with a quote');
        expect(page).toContain('Worst jump of the forward rate');
        expect(page).toContain('from TRY-TLREF');
        expect(page).not.toContain('Age of the oldest input');
        expect(page).toContain('The last build of this object left no message.');
    });

    it('lists the messages of the last build: severity, instant, step, code and text', () => {
        const page = draw('building', [
            {
                ...ladder,
                messages: [
                    {
                        severity: 'error',
                        at: '2026-12-07T10:15:00Z',
                        step: 'apply',
                        code: 'refused',
                        text: 'No curve of TRY is published at or before the as-of.',
                        about: {
                            kind: 'curve',
                            key: 'a-config',
                            name: 'TRY-TLREF',
                            partyId: ladder.partyId,
                        },
                    },
                    {
                        severity: 'warning',
                        at: '2026-12-07T10:15:00Z',
                        step: 'other_step',
                        code: 'deferred',
                        text: 'The inputs have not arrived.',
                    },
                ],
            },
        ]);

        expect(page).toContain('Messages of the last build');
        expect(page).toContain('Error');
        expect(page).toContain('Apply of the request');
        expect(page).toContain('Refused');
        expect(page).toContain('No curve of TRY is published at or before the as-of.');
        expect(page).toContain('Warning');
        expect(page).toContain('Deferred');
        expect(page).toContain('other_step');
        expect(page).toContain('2026');
        expect(page).not.toContain('The last build of this object left no message.');
        expect(page).toContain(
            `href="/market-data/published-curves/TRY-TLREF?party=${ladder.party}"`,
        );
    });

    it('links a message about a spot to the instruments of its pair', () => {
        const page = draw('building', [
            {
                ...ladder,
                messages: [
                    {
                        severity: 'error',
                        at: '2026-12-07T10:15:00Z',
                        step: 'raise',
                        code: 'refused',
                        text: 'No spot of EUR/TRY was observed at or before the as-of.',
                        about: { kind: 'fx_spot', key: 'EUR/TRY', name: 'EUR/TRY', partyId: '' },
                    },
                ],
            },
        ]);

        expect(page).toContain('href="/market-data/instruments?q=EUR%20TRY"');
    });

    it('says no measure is red or amber for a green object', () => {
        const page = draw('building', [{ ...ladder, measures: [], inherited: [] }]);

        expect(page).toContain('No measure is red or amber.');
    });

    it('says the set is not in use when the read does not hold it', () => {
        expect(draw('building', [])).toContain('This set is not in use');
    });
});

describe('the Made from tab', () => {
    const surface: ProducedObject = {
        ...object('EUR/TRY smile', 'amber', 'green'),
        kind: 'fx_vol_surface',
        assetClass: 'fx',
        subjectId: 'blueprint',
        inputs: [
            {
                kind: 'fx_forward',
                subjectId: ladder.subjectId,
                partyId: 'party',
                name: 'EUR/TRY',
                inUse: true,
            },
        ],
    };

    it('links each input, and says which is not in use', () => {
        const page = draw('madeFrom', [ladder], []);

        expect(page).toContain('href="/market-data/published-curves/TRY-TLREF?party=ACMCOR"');
        expect(page).toContain('href="/market-data/published-curves/EUR-ESTR?party=ACMCOR"');
        expect(page.match(/not in use/g)).toHaveLength(1);
    });

    it('lists the objects in use that read this one, each a link to its page', () => {
        const page = draw('madeFrom', [ladder], [funding, ladder, surface]);

        expect(page).toContain(
            'href="/market-data/published-surfaces/blueprint/2026-12-07T00%3A00%3A00Z"',
        );
        expect(page).toContain('EUR/TRY smile');
        expect(page).not.toContain('No produced object in use reads this object.');
    });

    it('says so when nothing reads the object, and when it reads nothing', () => {
        const page = draw('madeFrom', [{ ...ladder, inputs: [] }], [funding]);

        expect(page).toContain('This object reads no produced object.');
        expect(page).toContain('No produced object in use reads this object.');
    });

    it('states the failure of the read of the readers and still draws the inputs', () => {
        const page = draw('madeFrom', [ladder], new Error('forbidden'));

        expect(page).toContain('forbidden');
        expect(page).toContain('TRY-TLREF');
    });
});

describe('measureNumber', () => {
    it('keeps six significant digits and names the unit when there is one', () => {
        expect(measureNumber(0.123456789, '')).toBe('0.123457');
        expect(measureNumber(30, 'min')).toBe('30 min');
        expect(measureNumber(0, 'bp')).toBe('0 bp');
    });

    it('writes a small number in full and not as an exponent', () => {
        expect(measureNumber(0.00000012345678, 'rate')).toBe('0.000000123457 rate');
        expect(measureNumber(1234567.89, '')).toBe('1234570');
    });
});
