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
import { renderToStaticMarkup } from 'react-dom/server';
import { MemoryRouter } from 'react-router';
import { TranslationProvider } from '../i18n/Provider.js';
import type { ReportBookReadinessView } from '@ores/wire-protocol/browser';
import { RunReadinessList, bookTitleOf } from './RunReadiness.js';

/**
 * What a run left out, book by book. What is checked is what a reader follows:
 * the book a figure belongs to, the trades the run left out, and the market
 * addresses that stopped each one.
 */

const TRADE = '28e6d1c3-b0aa-55fa-9c14-142e3e34092e';
const OTHER = '9f8e7d6c-1111-4222-8333-444455556666';

const book = (over: Partial<ReportBookReadinessView>): ReportBookReadinessView => ({
    book_id: 'b1000000-0000-4000-8000-000000000001',
    book_name: 'EMEA Rates Flow',
    booked: 3,
    valued: 1,
    not_valued: 2,
    unvalued: [
        {
            trade_id: TRADE,
            addresses: [{ oresmd_uri: 'Yield/USD/USD1D', gap_cause: 'no point at the as-of' }],
        },
        {
            trade_id: OTHER,
            addresses: [
                { oresmd_uri: 'Credit/ACME/5Y', gap_cause: 'no series' },
                { oresmd_uri: 'FX/EUR/USD', gap_cause: 'series could not be read' },
            ],
        },
    ],
    ...over,
});

function render(books: readonly ReportBookReadinessView[]): string {
    return renderToStaticMarkup(
        <TranslationProvider>
            <MemoryRouter>
                <RunReadinessList books={books} />
            </MemoryRouter>
        </TranslationProvider>,
    );
}

/** The book that valued everything it held. */
const CLEAN = book({
    book_id: 'b2000000-0000-4000-8000-000000000002',
    book_name: 'Equity Derivatives',
    booked: 2,
    valued: 2,
    not_valued: 0,
    unvalued: [],
});

describe('the readiness of a run', () => {
    it('states the three counts of each book beside the book they are of', () => {
        const html = render([book({}), CLEAN]);

        expect(html).toContain('EMEA Rates Flow');
        expect(html).toContain('Equity Derivatives');
        expect(html).toContain('In the scope');
        expect(html).toContain('Valued');
        expect(html).toContain('Left out');
        expect(html).toContain('2 trades left out');
    });

    it('links each trade the run left out to that trade, with every address that stopped it', () => {
        const html = render([book({})]);

        expect(html).toContain(`href="/trading/trades/${TRADE}"`);
        expect(html).toContain(`href="/trading/trades/${OTHER}"`);
        expect(html).toContain('Yield/USD/USD1D');
        expect(html).toContain('no point at the as-of');
        // A trade is left out for every address it named, so a second address
        // standing beside the first is the whole reason and not the first of it.
        expect(html).toContain('Credit/ACME/5Y');
        expect(html).toContain('FX/EUR/USD');
        expect(html).toContain('series could not be read');
    });

    it('says a book that lost nothing lost nothing, and lists no trade under it', () => {
        const html = render([CLEAN]);

        expect(html).toContain('nothing left out');
        expect(html).not.toContain('/trading/trades/');
    });

    it('says the run valued nothing when its scope held no trade, rather than drawing every book as clean', () => {
        const html = render([]);

        expect(html).toContain('This run valued nothing');
        expect(html).not.toContain('nothing left out');
    });

    it('states how many were left out and named apart when the two differ', () => {
        // A record that states a loss without naming every trade must not read
        // as a complete list of what the run lost.
        const html = render([book({ not_valued: 3 })]);

        expect(html).toContain('The run states 3 left out and names 2 of them.');
    });

    it('names a book by its id when its name could not be read', () => {
        const unnamed = book({ book_name: '' });

        expect(bookTitleOf(unnamed)).toBe('b1000000');
        expect(render([unnamed])).toContain('b1000000');
    });
});
