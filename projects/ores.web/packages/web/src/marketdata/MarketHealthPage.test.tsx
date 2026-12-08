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
import { MemoryRouter, Route, Routes } from 'react-router';
import type {
    ProducedHealth,
    ProducedObject,
    ProducedObjects,
    ProducedRef,
} from '../api/client.js';
import { TranslationProvider } from '../i18n/Provider.js';
import { MarketHealthPage, marketHealthKey } from './MarketHealthPage.js';

const PARTY = 'da9faf87-b643-4a60-b76a-2c66fb1ad17b';

const tryCurve: ProducedRef = {
    kind: 'curve',
    subjectId: 'c0000000-0000-4000-8000-000000000001',
    partyId: PARTY,
    name: 'TRY-TLREF',
    inUse: true,
    series: { uri: '', provider: '' },
};

function object(over: Partial<ProducedObject>): ProducedObject {
    return {
        kind: 'curve',
        assetClass: 'rates',
        name: 'USD-SOFR',
        subjectId: 'c0000000-0000-4000-8000-000000000002',
        publishId: 'p0000000-0000-4000-8000-000000000002',
        partyId: PARTY,
        party: 'ACMCOR',
        series: { uri: '', provider: '' },
        asOf: '2026-12-07 00:00:00Z',
        builtAt: '2026-12-07 09:00:00Z',
        health: 'green',
        ownHealth: 'green',
        measures: [],
        inputs: [],
        inherited: [],
        messages: [],
        ...over,
    };
}

const copCurve = object({
    name: 'COP-IBR',
    publishId: 'p0000000-0000-4000-8000-000000000003',
    health: 'amber',
    ownHealth: 'amber',
    measures: [
        {
            code: 'forward_jump_worst',
            value: 0.0233,
            limit: 0.02,
            sense: 'at_most',
            unit: 'rate',
            grade: 'amber',
            where: ['30Y'],
        },
        {
            code: 'pillars_quoted',
            value: 7,
            limit: 7,
            sense: 'at_least',
            unit: 'pillars',
            grade: 'green',
            where: [],
        },
    ],
});

const trySurface = object({
    kind: 'fx_vol_surface',
    assetClass: 'fx',
    name: 'EURTRY_SSVI',
    subjectId: 'b0000000-0000-4000-8000-000000000004',
    publishId: 'p0000000-0000-4000-8000-000000000004',
    health: 'amber',
    ownHealth: 'green',
    inherited: [{ source: tryCurve, measure: 'forward_jump_worst', grade: 'amber', chain: [] }],
});

const market: ProducedObjects = {
    objects: [copCurve, trySurface, object({})],
    total: 3,
    healthCounts: [
        { assetClass: 'fx', kind: 'fx_forward', health: 'none', count: 140 },
        { assetClass: 'fx', kind: 'fx_vol_surface', health: 'amber', count: 8 },
        { assetClass: 'fx', kind: 'fx_vol_surface', health: 'green', count: 132 },
        { assetClass: 'rates', kind: 'curve', health: 'amber', count: 12 },
        { assetClass: 'rates', kind: 'curve', health: 'green', count: 140 },
    ],
    measureCounts: [
        { code: 'forward_jump_worst', assetClass: 'rates', stated: 152, notGreen: 12 },
        { code: 'pillars_quoted', assetClass: 'rates', stated: 152, notGreen: 0 },
        { code: 'pillars_quoted', assetClass: 'fx', stated: 140, notGreen: 0 },
        { code: 'a_measure_of_a_later_build', assetClass: 'fx', stated: 140, notGreen: 1 },
    ],
    lacks: [],
};

const nothing: ProducedObjects = {
    objects: [],
    total: 0,
    healthCounts: [],
    measureCounts: [],
    lacks: [],
};

function page(client: QueryClient, query: string): string {
    return renderToStaticMarkup(
        <QueryClientProvider client={client}>
            <TranslationProvider>
                <MemoryRouter initialEntries={[`/market-data/health${query}`]}>
                    <Routes>
                        <Route path="/market-data/health" element={<MarketHealthPage />} />
                    </Routes>
                </MemoryRouter>
            </TranslationProvider>
        </QueryClientProvider>,
    );
}

function newClient(): QueryClient {
    return new QueryClient({
        defaultOptions: { queries: { retry: false, retryOnMount: false } },
    });
}

function render(view: ProducedObjects, tab = 'overview', health: ProducedHealth | '' = ''): string {
    const client = newClient();
    client.setQueryData(marketHealthKey(tab, health), view);
    const query = new URLSearchParams();
    if (tab !== 'overview') query.set('tab', tab);
    if (health !== '') query.set('health', health);
    const text = query.toString();
    return page(client, text === '' ? '' : `?${text}`);
}

const neverBuilt = object({
    kind: 'fx_forward',
    assetClass: 'fx',
    name: 'EUR/TRY',
    subjectId: 'EUR/TRY',
    publishId: '',
    builtAt: '',
    health: 'red',
    ownHealth: 'red',
    messages: [
        {
            severity: 'error',
            at: '2026-12-07 09:00:00Z',
            step: 'raise',
            code: 'refused',
            text: 'No curve of TRY is published.',
        },
    ],
});

const noSpot = {
    kind: 'fx_spot',
    key: 'XPT/USD',
    objectKind: 'fx_forward',
    assetClass: 'fx',
    partyId: 'party',
    party: 'ACMCOR',
    objects: ['XPT/USD'],
} as const;

describe('MarketHealthPage', () => {
    it('draws the overview and one tab for each asset class, in the form of the other pages', () => {
        const html = render(market);

        expect(html).toContain('role="tablist"');
        expect(html).toContain('aria-label="Views of market health"');
        expect(html).toMatch(/aria-selected="true"[^>]*>Overview</);
        expect(html).toMatch(/aria-selected="false"[^>]*>FX</);
        expect(html).toMatch(/aria-selected="false"[^>]*>Interest rates</);
        expect(render(market, 'rates')).toMatch(/aria-selected="true"[^>]*>Interest rates</);
    });

    it('opens the overview for a tab the page does not have', () => {
        const client = newClient();
        client.setQueryData(marketHealthKey(), market);
        const html = page(client, '?tab=equity');

        expect(html).toMatch(/aria-selected="true"[^>]*>Overview</);
        expect(html).toContain('All asset classes: ');
    });

    it('adds the counts of the server into a ring for all and one for each asset class', () => {
        const html = render(market);

        expect(html).toContain('All asset classes: 272 green, 20 amber, 0 red, 140 with no health');
        expect(html).toContain('FX: 132 green, 8 amber, 0 red, 140 with no health');
        expect(html).toContain('Interest rates: 140 green, 12 amber, 0 red, 0 with no health');
        expect(html).toContain('432 objects');
    });

    it('opens the tab of an asset class from its name and from each of its counts', () => {
        const html = render(market);

        expect(html).toContain('href="/market-data/health?tab=fx"');
        expect(html).toContain('href="/market-data/health?tab=rates"');
        expect(html).toContain('href="/market-data/health?tab=rates&amp;health=amber"');
        expect(html).not.toContain('href="/market-data/health?tab=rates&amp;health=red"');
    });

    it('lists no object on the overview', () => {
        const html = render(market);

        expect(html).not.toContain('Objects to open');
        expect(html).not.toContain('COP-IBR');
    });

    it('draws one ring for each kind of object on the tab of an asset class', () => {
        const fx = render(market, 'fx');
        const rates = render(market, 'rates');

        expect(fx).toContain('Forward ladders: 0 green, 0 amber, 0 red, 140 with no health');
        expect(fx).toContain('FX volatility surfaces: 132 green, 8 amber, 0 red, 0 with no health');
        expect(fx).not.toContain('Curves: ');
        expect(rates).toContain('Curves: 140 green, 12 amber, 0 red, 0 with no health');
        expect(rates).not.toContain('All asset classes: ');
    });

    it('opens the list of a kind from its count, with the health in the address', () => {
        const fx = render(market, 'fx');
        const rates = render(market, 'rates');

        expect(rates).toContain('href="/market-data/published-curves?f.health=amber"');
        expect(fx).toContain('href="/market-data/published-surfaces?f.health=green"');
        expect(fx).toContain('href="/market-data/fx-forwards"');
        expect(rates).not.toContain('href="/market-data/published-curves?f.health=red"');
    });

    it('says that a kind with no object has none in use', () => {
        expect(render(market, 'rates')).toContain('None in use');
    });

    it('lists the measures that are not green, and counts the ones it leaves out', () => {
        const html = render(market);

        expect(html).toContain('Worst jump of the forward rate');
        expect(html).toContain('12 of 152 not green');
        expect(html).toContain('1 more measure is green in every asset class');
    });

    it('lists on a tab the measures of its asset class alone', () => {
        const rates = render(market, 'rates');

        expect(rates).toContain('12 of 152 not green');
        expect(rates).toContain('1 more measure of this asset class is green and is not listed.');
        expect(rates).not.toContain('a_measure_of_a_later_build');
    });

    it('shows a measure this build does not know as its code', () => {
        expect(render(market)).toContain('a_measure_of_a_later_build');
    });

    it('lists the red and the amber objects of the tab, and no green one', () => {
        const html = render(market, 'rates');

        // The page of a curve reads the party by its code, so the link names the code.
        expect(html).toContain('href="/market-data/published-curves/COP-IBR?party=ACMCOR"');
        expect(html).not.toContain('USD-SOFR');
        expect(html).toContain('10 more are not listed.');
    });

    it('states an object with no set as never built, with the reason and no link', () => {
        const html = render({ ...market, objects: [neverBuilt] }, 'fx');

        expect(html).toContain('<span>EUR/TRY</span>');
        expect(html).toContain('Never built. No curve of TRY is published.');
        expect(html).not.toContain('pair=EUR%2FTRY');
    });

    it('names the source of an inherited fault and links to it', () => {
        const html = render(market, 'fx');

        expect(html).toContain('inherited');
        expect(html).toContain('href="/market-data/published-curves/TRY-TLREF?party=ACMCOR"');
        expect(html).toContain('this object');
    });

    it('lists every object of the health the address names, and keeps the tab in each link', () => {
        const html = render({ ...market, objects: [object({})], total: 272 }, 'rates', 'green');

        expect(html).toContain('USD-SOFR');
        expect(html).toContain('Showing: Green');
        expect(html).toContain('271 more are not listed.');
        expect(html).toContain('href="/market-data/health?tab=rates&amp;health=amber"');
        expect(html).toContain('href="/market-data/health?tab=rates"');
    });

    it('draws a ring of the spots on the FX tab, whose counts list them on the tab', () => {
        const html = render(
            {
                ...market,
                healthCounts: [
                    ...market.healthCounts,
                    { assetClass: 'fx', kind: 'fx_spot', health: 'green', count: 70 },
                    { assetClass: 'fx', kind: 'fx_spot', health: 'amber', count: 6 },
                ],
            },
            'fx',
        );

        expect(html).toContain('Spots: 70 green, 6 amber, 0 red, 0 with no health');
        expect(html).toContain('>6 amber</a>');
        expect(html).toContain('<h2 class="text-sm font-medium">Spots</h2>');
    });

    it('opens the series of a spot that is not green, and of a spot a fault comes from', () => {
        const series = {
            uri: 'oresmd://fx/EUR?type=series&instrument=fx_spot&quote=rate&ccy=TRY',
            provider: 'bloomberg',
        };
        const spot = object({
            kind: 'fx_spot',
            assetClass: 'fx',
            name: 'EUR/TRY',
            subjectId: 's0000000-0000-4000-8000-000000000009',
            publishId: '',
            series,
            health: 'amber',
            ownHealth: 'amber',
            measures: [
                {
                    code: 'spot_moves',
                    value: 0,
                    limit: 1,
                    sense: 'at_least',
                    unit: 'moves',
                    grade: 'amber',
                    where: [],
                    messages: [],
                },
            ],
        });
        const ladder = object({
            kind: 'fx_forward',
            assetClass: 'fx',
            name: 'EUR/TRY',
            subjectId: 'EUR/TRY',
            publishId: 'p0000000-0000-4000-8000-000000000010',
            health: 'amber',
            ownHealth: 'none',
            inherited: [
                {
                    source: {
                        kind: 'fx_spot',
                        subjectId: spot.subjectId,
                        partyId: PARTY,
                        name: 'EUR/TRY',
                        inUse: true,
                        series,
                    },
                    measure: 'spot_moves',
                    grade: 'amber',
                    chain: [],
                },
            ],
        });
        const html = render({ ...market, objects: [spot, ladder] }, 'fx');
        const page =
            'href="/market-data/fixings?uri=oresmd%3A%2F%2Ffx%2FEUR%3Ftype%3Dseries%26instrument%3Dfx_spot%26quote%3Drate%26ccy%3DTRY&amp;label=EUR%2FTRY&amp;provider=bloomberg"';

        expect(html.split(page).length - 1).toBe(2);
        expect(html).toContain('>Spot</td>');
        expect(html).toContain('Moves among the newest spots');
        expect(html).not.toContain('Never built');
    });

    it('names the party of each object when the list holds more than one party', () => {
        const other = { ...copCurve, publishId: 'p-other', partyId: 'other', party: 'Acme Bank' };
        const html = render({ ...market, objects: [copCurve, other] }, 'rates');

        expect(html).toContain('Acme Bank');
        expect(html).toContain('>ACMCOR</td>');
        expect(render(market, 'rates')).not.toContain('>ACMCOR</td>');
    });

    it('states the objects that lack an input as one line for each kind of input', () => {
        const html = render({ ...market, lacks: [noSpot] });

        expect(html).toContain('1 object was never built: no spot was observed for it.');
        expect(html).toContain('href="/market-data/readiness#not-set-up"');
        expect(html).not.toContain('XPT/USD');
    });

    it('states on a tab the lacks of its asset class alone', () => {
        const view = { ...market, lacks: [noSpot] };

        expect(render(view, 'fx')).toContain('1 object was never built');
        expect(render(view, 'rates')).not.toContain('never built');
    });

    it('states the objects that lack an input when nothing is in use', () => {
        const html = render({
            ...nothing,
            lacks: [
                {
                    kind: 'funding_curve',
                    key: 'HUF',
                    objectKind: 'fx_forward',
                    assetClass: 'fx',
                    partyId: 'party',
                    party: 'ACMCOR',
                    objects: ['EUR/HUF', 'USD/HUF'],
                },
            ],
        });

        expect(html).toContain('2 objects were never built');
        expect(html).toContain('No curve, ladder or surface is in use.');
    });

    it('says why an object has no health', () => {
        expect(render(market)).toContain('A forward ladder is one');
        expect(render(market, 'fx')).toContain('A forward ladder is one');
        expect(render(market, 'rates')).not.toContain('A forward ladder is one');
    });

    it('links to Market readiness', () => {
        expect(render(market)).toContain('href="/market-data/readiness"');
    });

    it('states a market with nothing in use as one sentence', () => {
        expect(render(nothing)).toContain('No curve, ladder or surface is in use.');
        expect(render(nothing, 'fx')).toContain('No object of this asset class is in use.');
    });

    it('states a calm market as a sentence in place of an empty table', () => {
        const calm: ProducedObjects = {
            objects: [object({})],
            total: 1,
            healthCounts: [{ assetClass: 'rates', kind: 'curve', health: 'green', count: 1 }],
            measureCounts: [
                { code: 'pillars_quoted', assetClass: 'rates', stated: 1, notGreen: 0 },
            ],
            lacks: [],
        };

        expect(render(calm)).toContain('Every measure is green in every asset class.');
        const rates = render(calm, 'rates');
        expect(rates).toContain('Every measure of this asset class is green.');
        expect(rates).toContain('No object is red or amber.');
    });

    it('states a failed read with the way to try again', () => {
        const client = newClient();
        const query = client.getQueryCache().build(client, { queryKey: marketHealthKey() });
        query.setState({
            status: 'error',
            error: new Error('the market data service did not answer'),
            fetchStatus: 'idle',
        });
        const html = page(client, '');

        expect(html).toContain('the market data service did not answer');
        expect(html).toContain('role="tablist"');
    });
});
