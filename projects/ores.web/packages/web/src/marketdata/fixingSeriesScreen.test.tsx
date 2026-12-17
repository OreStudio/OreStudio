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
import type { FixingSeries } from '../api/client.js';
import { TranslationProvider } from '../i18n/Provider.js';
import { FixingSeriesPage } from './FixingSeriesPage.js';

const URI = 'oresmd://fx/EUR?type=fixing&index=fx&source=ECB&ccy=USD';

const SERIES: FixingSeries = {
    series: {
        id: 's1',
        oresmd_uri: URI,
        provider_code: 'ecb',
        version: 1,
        derivation_kind: 'OBSERVED',
        derivation_config_version: 0,
    },
    publisher: { code: 'ecb', name: 'European Central Bank' },
    values: {
        first: '2026-10-29',
        last: '2026-10-30',
        count: 2,
        rows: [
            { date: '2026-10-29', value: '1.16' },
            { date: '2026-10-30', value: '1.15' },
        ],
    },
    sources: [],
    sources_as_of: null,
    sources_read: true,
    feeds: [
        {
            id: 'f1',
            name: 'ecb-frankfurter',
            service: 'end_of_day',
            session_code: 'frankfurter-eu',
            environment: 'production',
            supplier_name: 'Frankfurter',
        },
    ],
};

/** The same item, with one day a party stated beside the days the source stated. */
const SERIES_WITH_STATED: FixingSeries = {
    ...SERIES,
    values: {
        ...SERIES.values!,
        count: 3,
        last: '2026-10-31',
        rows: [
            ...SERIES.values!.rows,
            { date: '2026-10-31', value: '1.1400', source: 'manual.operator' },
        ],
    },
};

/** A person's access, holding one role that may state a fixing day. */
const ACCESS = {
    roles: [
        {
            id: '11111111-1111-4111-8111-111111111111',
            version: 1,
            name: 'Operations',
            description: 'Operations',
            service: false,
            registrationDefault: false,
            requestable: false,
            permissionCodes: ['marketdata::market_fixings:write'],
        },
    ],
};

function render(uri: string, label?: string): string {
    const client = new QueryClient({ defaultOptions: { queries: { retry: false } } });
    client.setQueryData(['fixing-series', uri], SERIES);
    const at = `/market-data/fixings?uri=${encodeURIComponent(uri)}`;
    return renderToStaticMarkup(
        <QueryClientProvider client={client}>
            <TranslationProvider>
                <MemoryRouter
                    initialEntries={[
                        label === undefined ? at : `${at}&label=${encodeURIComponent(label)}`,
                    ]}
                >
                    <FixingSeriesPage />
                </MemoryRouter>
            </TranslationProvider>
        </QueryClientProvider>,
    );
}

describe('the fixing series screen', () => {
    it('draws the stored values and the feed that carried them', () => {
        const html = render(URI);

        expect(html).toContain('European Central Bank');
        expect(html).toContain('2026-10-30');
        expect(html).toContain('1.1500'.slice(0, 4));
        expect(html).toContain('ecb-frankfurter');
        expect(html).toContain('Frankfurter');
    });

    it('keeps the name the list gave the item, in the trail and the header', () => {
        const html = render(URI, 'EUR/USD');

        expect(html).toContain('EUR/USD');
        expect(html).toContain('Fixing observations');
        expect(html).toContain('Back to fixing observations');
        expect(html).toContain('The fixings of EUR/USD');
    });

    it('marks a day a party stated and offers to release it', () => {
        const client = new QueryClient({ defaultOptions: { queries: { retry: false } } });
        client.setQueryData(['fixing-series', URI], SERIES_WITH_STATED);
        client.setQueryData(['my-access'], ACCESS);
        const at = `/market-data/fixings?uri=${encodeURIComponent(URI)}`;
        const html = renderToStaticMarkup(
            <QueryClientProvider client={client}>
                <TranslationProvider>
                    <MemoryRouter initialEntries={[at]}>
                        <FixingSeriesPage />
                    </MemoryRouter>
                </TranslationProvider>
            </QueryClientProvider>,
        );

        expect(html).toContain('Stated by the party');
        expect(html).toContain('Release');
        // The two days the source stated read as such, so the mark is the stated day's alone.
        expect(html.match(/Stated by the party/g)).toHaveLength(1);
    });

    it('offers the form to a person who may write a fixing', () => {
        const client = new QueryClient({ defaultOptions: { queries: { retry: false } } });
        client.setQueryData(['fixing-series', URI], SERIES);
        client.setQueryData(['my-access'], ACCESS);
        const at = `/market-data/fixings?uri=${encodeURIComponent(URI)}`;
        const html = renderToStaticMarkup(
            <QueryClientProvider client={client}>
                <TranslationProvider>
                    <MemoryRouter initialEntries={[at]}>
                        <FixingSeriesPage />
                    </MemoryRouter>
                </TranslationProvider>
            </QueryClientProvider>,
        );

        expect(html).toContain('State a day the platform did not');
        expect(html).toContain('State the day');
        // The day and the value are typed, the reason is chosen and the explanation is written.
        expect(html.match(/<input/g)).toHaveLength(2);
        expect(html.match(/<textarea/g)).toHaveLength(1);
        expect(html.match(/<select/g)).toHaveLength(1);
    });

    it('offers neither the form nor a release to a person who may not write a fixing', () => {
        const client = new QueryClient({ defaultOptions: { queries: { retry: false } } });
        client.setQueryData(['fixing-series', URI], SERIES_WITH_STATED);
        const at = `/market-data/fixings?uri=${encodeURIComponent(URI)}`;
        const html = renderToStaticMarkup(
            <QueryClientProvider client={client}>
                <TranslationProvider>
                    <MemoryRouter initialEntries={[at]}>
                        <FixingSeriesPage />
                    </MemoryRouter>
                </TranslationProvider>
            </QueryClientProvider>,
        );

        // The day still reads as stated, so nobody mistakes it for the source's.
        expect(html).toContain('Stated by the party');
        expect(html).not.toContain('State a day the platform did not');
        expect(html).not.toContain('Release');
    });

    it('names the item by its address when the address carried no name', () => {
        const html = render(URI);

        expect(html).toContain('>oresmd://fx/EUR?type=fixing');
        expect(html).not.toContain('Back to market data');
    });
});
