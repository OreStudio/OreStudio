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
import { QueryClient, QueryClientProvider } from '@tanstack/react-query';
import { renderToStaticMarkup } from 'react-dom/server';
import { MemoryRouter, Route, Routes } from 'react-router';
import type { MarketReadinessView } from '@ores/wire-protocol/browser';
import { TranslationProvider } from '../i18n/Provider.js';
import { MarketReadinessPage, marketReadinessKey } from './MarketReadinessPage.js';

/**
 * The readiness screen, as a person reads it.
 *
 * The read is seeded in the query cache, so the screen draws its loaded state
 * without a server. What is checked is the screen: the counts it was given, the
 * words the same codes are shown as, the links behind an address, and what a
 * cause narrows the view to.
 */

const BOOK = 'af706f11-c3a8-50bf-b911-8d7ab90c06bb';
const TRADE = '3a7a4b46-9d13-5dcd-a143-4452a52ddb87';
const SERIES =
    'oresmd://ir/GBP?type=series&instrument=zero&quote=rate&curve_id=GBP1D&day_counter=ACT/365.FIXED';

const population: MarketReadinessView = {
    booked: 165,
    complete: 154,
    excluded: 11,
    breaks: [
        {
            gap_cause: 'no_point',
            remedy_code: 'extend_series',
            addresses: 1,
            trades: 11,
            books: 1,
            trades_freed: 10,
        },
        {
            gap_cause: 'no_series',
            remedy_code: 'fix_reference_data',
            addresses: 1,
            trades: 1,
            books: 1,
            trades_freed: 0,
        },
    ],
    books: [
        {
            book_id: BOOK,
            book_name: 'GBP Vanilla Swaps',
            booked: 165,
            complete: 154,
            excluded: 11,
        },
    ],
    trades: [
        {
            trade_id: TRADE,
            book_id: BOOK,
            complete: false,
            gaps: [{ oresmd_uri: SERIES, gap_cause: 'no_point', remedy_code: 'extend_series' }],
        },
        {
            trade_id: 'b0a1c2d3-0000-0000-0000-000000000000',
            book_id: BOOK,
            complete: false,
            gaps: [
                {
                    oresmd_uri: 'oresmd://security/POP1ZIJUHJ9T8?type=fixing&index=bond',
                    gap_cause: 'no_series',
                    remedy_code: 'fix_reference_data',
                },
            ],
        },
        {
            trade_id: 'c0a1c2d3-0000-0000-0000-000000000000',
            book_id: BOOK,
            complete: true,
            gaps: [],
        },
    ],
};

function render(view: MarketReadinessView, query = ''): string {
    const client = new QueryClient({
        defaultOptions: { queries: { retry: false, retryOnMount: false } },
    });
    client.setQueryData(marketReadinessKey, view);
    return renderToStaticMarkup(
        <QueryClientProvider client={client}>
            <TranslationProvider>
                <MemoryRouter initialEntries={[`/market-data/readiness${query}`]}>
                    <Routes>
                        <Route path="/market-data/readiness" element={<MarketReadinessPage />} />
                    </Routes>
                </MemoryRouter>
            </TranslationProvider>
        </QueryClientProvider>,
    );
}

describe('MarketReadinessPage', () => {
    it('lists the inputs the parties are not set up with, by what is missing', () => {
        const client = new QueryClient({
            defaultOptions: { queries: { retry: false, retryOnMount: false } },
        });
        client.setQueryData(marketReadinessKey, population);
        client.setQueryData(['market-not-set-up'], {
            objects: [],
            total: 0,
            healthCounts: [],
            measureCounts: [],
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
        const html = renderToStaticMarkup(
            <QueryClientProvider client={client}>
                <TranslationProvider>
                    <MemoryRouter initialEntries={['/market-data/readiness']}>
                        <Routes>
                            <Route
                                path="/market-data/readiness"
                                element={<MarketReadinessPage />}
                            />
                        </Routes>
                    </MemoryRouter>
                </TranslationProvider>
            </QueryClientProvider>,
        );

        expect(html).toContain('id="not-set-up"');
        expect(html).toContain('No funding curve');
        expect(html).toContain('EUR/HUF, USD/HUF');
    });

    it('states the three counts the server decided, and none it derives', () => {
        const html = render(population);

        expect(html).toContain('Trades booked');
        expect(html).toContain('165');
        expect(html).toContain('154');
        expect(html).toContain('Left out');
        expect(html).toContain('11');
    });

    it('states each cause with its remedy, what it costs and what it would free', () => {
        const html = render(population);

        expect(html).toContain('no point at the date');
        expect(html).toContain('extend the series');
        expect(html).toContain('1 address');
        expect(html).toContain('11 trades');
        expect(html).toContain('1 book');
        expect(html).toContain('Settling it frees 10 trades');

        expect(html).toContain('a series it does not hold');
        expect(html).toContain('fix the reference data');
        expect(html).toContain('Settling it frees no trade on its own.');
    });

    it('names the book that holds the trades it lost', () => {
        const html = render(population);

        expect(html).toContain('GBP Vanilla Swaps');
        expect(html).toContain('165 trades');
        expect(html).toContain('11 left out');
    });

    it('links every address that stopped a trade to the page that holds it', () => {
        const html = render(population);

        // The trade is a link of the application, and the address is a link to
        // its series page whether or not a series exists behind it.
        expect(html).toContain(`href="/trading/trades/${TRADE}"`);
        expect(html).toContain(`href="/market-data/fixings?uri=${encodeURIComponent(SERIES)}"`);
    });

    it('draws no trade the market answered', () => {
        const html = render(population);

        expect(html).not.toContain('c0a1c2d3-0000-0000-0000-000000000000');
    });

    it('narrows to one cause when the address names one, and says so', () => {
        const html = render(population, '?cause=no_point');

        expect(html).toContain('Narrowed to no point at the date.');
        expect(html).toContain(`href="/trading/trades/${TRADE}"`);
        // The bond trade is stopped by the other cause, so it is not shown.
        expect(html).not.toContain('b0a1c2d3-0000-0000-0000-000000000000');
    });

    it('states a calm population as one sentence rather than empty lists', () => {
        const calm: MarketReadinessView = {
            booked: 3,
            complete: 3,
            excluded: 0,
            breaks: [],
            books: [
                {
                    book_id: BOOK,
                    book_name: 'GBP Vanilla Swaps',
                    booked: 3,
                    complete: 3,
                    excluded: 0,
                },
            ],
            trades: [{ trade_id: TRADE, book_id: BOOK, complete: true, gaps: [] }],
        };
        const html = render(calm);

        expect(html).toContain('The market answers every trade this party booked.');
        expect(html).toContain('No trade is left out.');
    });
});
