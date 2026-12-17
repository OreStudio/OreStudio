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
import type { FeedGraph } from '../api/client.js';
import { TranslationProvider } from '../i18n/Provider.js';
import { SeriesGenerator } from './seriesGenerator.js';
import { nodePage } from './synthetic/feedNode.js';

const SERIES = 'oresmd://ir/USD?type=series&instrument=swaption&quote=rate_nvol';
const TERM = 'oresmd://ir/USD?type=fixing&index=cmb&name=UST&tenor=5Y';
const TERM_NODE = `${TERM} (ustreasury)`;
const CURVE = 'synthetic.bloomberg.ir.yield_curve.sofr.usd';

const GRAPH: FeedGraph = {
    node: 'derived-ir-vol',
    nodes: [
        {
            name: 'derived-ir-vol',
            kind: 'derived',
            provider_code: 'orestudio',
            feed_config_id: '',
            state: 'running',
            reason: 'It waits for the JGB fixings of JPY, which the store does not hold yet.',
            cause: '',
        },
        {
            name: TERM_NODE,
            kind: 'stored',
            provider_code: 'ustreasury',
            feed_config_id: '',
            state: 'running',
            reason: '',
            cause: '',
        },
        {
            name: CURVE,
            kind: 'upstream',
            provider_code: 'bloomberg',
            feed_config_id: 'c-usd',
            state: 'stopped',
            reason: 'An operator stopped it.',
            cause: '',
        },
    ],
    edges: [
        { node: 'derived-ir-vol', input: TERM_NODE, role: 'term_fixing' },
        { node: 'derived-ir-vol', input: CURVE, role: 'curve_process' },
    ],
};

function draw(graph: FeedGraph | undefined): string {
    const client = new QueryClient({ defaultOptions: { queries: { retry: false } } });
    if (graph !== undefined)
        client.setQueryData(['feed-graph', 'series', SERIES, 'orestudio'], graph);
    return renderToStaticMarkup(
        <QueryClientProvider client={client}>
            <TranslationProvider>
                <MemoryRouter>
                    <SeriesGenerator uri={SERIES} provider="orestudio" />
                </MemoryRouter>
            </TranslationProvider>
        </QueryClientProvider>,
    );
}

describe('SeriesGenerator', () => {
    it('states the node that makes the series, its state and what it reads', () => {
        const html = draw(GRAPH);

        expect(html).toContain('Generator');
        expect(html).toContain('Derived source');
        expect(html).toContain('derived-ir-vol');
        expect(html).toContain('It waits for the JGB fixings of JPY');
        expect(html).toContain('Term fixing');
        expect(html).toContain('Curve process');
        expect(html).toContain(
            `href="/market-data/fixings?uri=${encodeURIComponent(TERM)}&amp;provider=ustreasury"`,
        );
        expect(html).toContain('href="/market-data/synthetic/ir/c-usd"');
    });

    it('draws nothing for a series no node of the graph makes', () => {
        expect(draw({ node: '', nodes: [], edges: [] })).toBe('');
    });

    it('draws nothing while the graph is not read', () => {
        expect(draw(undefined)).toBe('');
    });
});

describe('a derived source and a stored series in the graph', () => {
    it('open on the provider of the source and on the page of the series', () => {
        expect(
            nodePage({
                kind: 'derived',
                name: 'derived-ir-vol',
                feed_config_id: '',
                provider_code: 'orestudio',
            }),
        ).toBe('/market-data/synthetic?tab=provider&provider=orestudio');
        expect(
            nodePage({
                kind: 'stored',
                name: TERM_NODE,
                feed_config_id: '',
                provider_code: 'ustreasury',
            }),
        ).toBe(`/market-data/fixings?uri=${encodeURIComponent(TERM)}&provider=ustreasury`);
    });
});
