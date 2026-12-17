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
import type { ReactNode } from 'react';
import { textOf } from '../textOf.js';
import { QueryClient, QueryClientProvider } from '@tanstack/react-query';
import { renderToStaticMarkup } from 'react-dom/server';
import { MemoryRouter, Route, Routes } from 'react-router';
import type { AccountAccess, HistoryVersion } from '@ores/wire-protocol/browser';
import type { ClassificationRow, RecordResourceView, RecordRow } from '../api/client.js';
import { TranslationProvider } from '../i18n/Provider.js';
import { CURRENCY_FIELDS, CurrenciesPage, CurrencyPage } from './currencies.js';
import { CurrencyPairPage } from './currencyPairs.js';
import { DeskGroupPage } from './deskGroups.js';
import { FIRST_PAGE, pageKey } from './RecordList.js';
import {
    ClassifiedValue,
    RecordDetails,
    revertChanges,
    valuesFromHistory,
    writeOf,
    type FieldSpec,
    offeredRecords,
} from './records.js';
import { reasonsFor } from './shared.js';
import { accessOf, resourceView } from './testSupport.js';
import { parseTimestamp, relativeTime } from '../ui/Time.js';

/**
 * The record screens, rendered from a seeded query cache, and the field table
 * that turns a form into a write and a history version back into a form.
 */

const REGISTRY: RecordResourceView[] = [
    resourceView('currencies', ['iso_code'], { search: true, sortable: ['iso_code', 'name'] }),
    resourceView('currency-groups', ['code']),
    resourceView('currency-countries', ['currency_iso_code', 'country_alpha2_code'], {
        versioned: false,
    }),
    resourceView('currency-memberships', ['currency_iso_code', 'currency_group_code'], {
        versioned: false,
    }),
    resourceView('currency-pairs', ['pair_code']),
    resourceView('pair-calendars', ['pair_code', 'calendar_code'], { versioned: false }),
];

const euro: RecordRow = {
    version: 2,
    iso_code: 'EUR',
    name: 'Euro',
    numeric_code: '978',
    symbol: 'E',
    fraction_symbol: 'c',
    fractions_per_unit: 100,
    rounding_type: 'Closest',
    rounding_precision: 2,
    format: '#,##0.00',
    monetary_nature: 'fiat',
    market_tier: 'g10',
    ore_currency_type: null,
    image_id: null,
    spot_days: 2,
    day_basis: 'ACT/360',
    base_precedence: 1,
};

function render(path: string, seed: (client: QueryClient) => void): string {
    const client = new QueryClient({ defaultOptions: { queries: { retry: false } } });
    client.setQueryData(['registry', 'refdata'], REGISTRY);
    client.setQueryData(['labels'], { labels: [], domains: {} });
    seed(client);
    return renderToStaticMarkup(
        <QueryClientProvider client={client}>
            <TranslationProvider>
                <MemoryRouter initialEntries={[path]}>
                    <Routes>
                        <Route path="/refdata/currencies" element={<CurrenciesPage />} />
                        <Route path="/refdata/currencies/:code" element={<CurrencyPage />} />
                        <Route path="/refdata/desk-groups/:code" element={<DeskGroupPage />} />
                        <Route
                            path="/refdata/currency-pairs/:code"
                            element={<CurrencyPairPage />}
                        />
                    </Routes>
                </MemoryRouter>
            </TranslationProvider>
        </QueryClientProvider>,
    );
}

describe('the field table', () => {
    const specs: FieldSpec[] = [
        { field: 'name', history: 'Name', kind: { kind: 'text' } },
        { field: 'spot_days', history: 'Spot Days', kind: { kind: 'int' } },
        { field: 'pip_factor', history: 'Pip Factor', kind: { kind: 'decimal' } },
        { field: 'end_of_month', history: 'End Of Month', kind: { kind: 'bool' }, optional: true },
        {
            field: 'ore_currency_type',
            history: 'Ore Currency Type',
            kind: { kind: 'text' },
            optional: true,
        },
        { field: 'description', history: 'Description', kind: { kind: 'text' }, blank: true },
    ];

    it('types each field as the server expects, writing null for an empty optional and empty for a blank', () => {
        expect(
            writeOf(specs, {
                name: ' Euro ',
                spot_days: '2',
                pip_factor: '0.0001',
                end_of_month: 'false',
                ore_currency_type: '',
                description: '',
            }),
        ).toEqual({
            name: 'Euro',
            spot_days: 2,
            pip_factor: 0.0001,
            end_of_month: false,
            ore_currency_type: null,
            description: '',
        });
    });

    it('reads an older version back by the names the history gives the fields', () => {
        const version: HistoryVersion = {
            version: 1,
            modifiedBy: 'priya',
            recordedAt: 't1',
            fields: [
                { name: 'Name', value: 'EURO' },
                { name: 'Spot Days', value: '3' },
            ],
            changes: [],
        };
        expect(valuesFromHistory(specs.slice(0, 2), version)).toEqual({
            name: 'EURO',
            spot_days: '3',
        });
    });

    it('covers every currency column the server writes, the flag among them', () => {
        expect(CURRENCY_FIELDS.map((spec) => spec.field).sort()).toEqual(
            Object.keys(euro)
                .filter((field) => field !== 'version')
                .sort(),
        );
    });
});

const currencies = { key: 'currencies' };

describe('the currency screens', () => {
    it('lists one page of currencies with the server total, Refresh, Add and the pager', () => {
        const html = render('/refdata/currencies', (client) => {
            client.setQueryData(pageKey(currencies, FIRST_PAGE), {
                rows: [euro],
                total: 168,
            });
            client.setQueryData(['my-access'], accessOf(['refdata::currencies:write']));
        });
        expect(html).toContain('Add currency');
        expect(html).toContain('Refresh');
        expect(html).toContain('Euro');
        expect(html).toContain('1–1 of 168');
        expect(html).toContain('Page size');
        expect(html).toContain('Load all');
        expect(html).toContain('Search…');
    });

    it('orders by a sortable column from the address, and marks it', () => {
        const html = render('/refdata/currencies?sort=name&desc=1', (client) => {
            client.setQueryData(
                pageKey(currencies, { ...FIRST_PAGE, sort: 'name', descending: true }),
                { rows: [euro], total: 1 },
            );
        });
        expect(html).toContain('aria-sort="descending"');
        expect(html).toContain('Name ↓');
    });

    it('says the list is empty, and offers Add to a writer', () => {
        const html = render('/refdata/currencies', (client) => {
            client.setQueryData(pageKey(currencies, FIRST_PAGE), {
                rows: [],
                total: 0,
            });
            client.setQueryData(['my-access'], accessOf(['*']));
        });
        expect(html).toContain('There are no currencies yet.');
    });

    it('shows a currency with its fields, Edit and Delete, and its links as tabs', () => {
        const html = render('/refdata/currencies/EUR', (client) => {
            client.setQueryData(['records', 'currencies', 'key', 'EUR'], euro);
            client.setQueryData(['my-access'], accessOf(['*']));
        });
        expect(html).toContain('ACT/360');
        expect(html).toContain('>Countries<');
        expect(html).toContain('>Desk groups<');
        expect(html).toContain('Edit');
        expect(html).toContain('Delete');
        expect(html).not.toContain('>Remove<');
        expect(html).toContain('Editable');
    });

    it('lists the countries on their own tab, each removable as a link', () => {
        const html = render('/refdata/currencies/EUR?tab=countries', (client) => {
            client.setQueryData(['records', 'currencies', 'key', 'EUR'], euro);
            client.setQueryData(
                ['records', 'countries'],
                [{ version: 1, alpha2_code: 'DE', name: 'Germany' }],
            );
            client.setQueryData(
                ['records', 'currency-countries', 'EUR'],
                [{ version: 1, currency_iso_code: 'EUR', country_alpha2_code: 'DE' }],
            );
            client.setQueryData(['my-access'], accessOf(['*']));
        });
        expect(html).toContain('Germany');
        expect(html).toContain('Remove');
    });

    it('is reached from Home through Reference data', () => {
        for (const path of ['/refdata/currencies', '/refdata/currencies/EUR']) {
            const html = render(path, (client) => {
                client.setQueryData(['records', 'currencies', 'key', 'EUR'], euro);
            });

            expect(html.indexOf('href="/"'), path).toBeGreaterThanOrEqual(0);
            expect(html.indexOf('href="/refdata"'), path).toBeGreaterThan(html.indexOf('href="/"'));
        }
    });

    it('ends the details with who last changed the record', () => {
        const html = render('/refdata/currencies/EUR', (client) => {
            client.setQueryData(['records', 'currencies', 'key', 'EUR'], {
                ...euro,
                modified_by: 'svc',
                performed_by: 'priya',
                recorded_at: '2026-10-04T22:10:00Z',
                change_reason_code: 'common.rectification',
                change_commentary: 'Fixed the symbol',
            });
        });
        expect(html).toContain('Last changed:');
        expect(textOf(html)).toContain('svc for priya');
        expect(html).toContain('common.rectification');
        expect(html).toContain('Fixed the symbol');
    });

    it('offers a reader no change', () => {
        const html = render('/refdata/currencies/EUR', (client) => {
            client.setQueryData(['records', 'currencies', 'key', 'EUR'], euro);
            client.setQueryData(['my-access'], accessOf(['refdata::currencies:read']));
        });
        expect(html).not.toContain('>Edit<');
        expect(html).not.toContain('Delete');
        expect(html).toContain('Read only');
    });
});

describe('the desk group screen', () => {
    it("lists the group's members on their own tab", () => {
        const html = render('/refdata/desk-groups/G11?tab=members', (client) => {
            client.setQueryData(['records', 'currency-groups', 'key', 'G11'], {
                version: 1,
                code: 'G11',
                name: 'Group of eleven',
                description: '',
                display_order: 10,
            });
            client.setQueryData(['records', 'currencies'], [euro]);
            client.setQueryData(
                ['records', 'currency-memberships'],
                [
                    { version: 1, currency_iso_code: 'EUR', currency_group_code: 'G11' },
                    { version: 1, currency_iso_code: 'NOK', currency_group_code: 'SCANDIES' },
                ],
            );
            client.setQueryData(['my-access'], accessOf(['*']));
        });
        expect(html).toContain('Group of eleven');
        expect(html).toContain('>Euro<');
        expect(html).not.toContain('NOK');
    });
});

describe('the currency pair screen', () => {
    const pair = {
        version: 1,
        pair_code: 'EUR/USD',
        base_currency: 'EUR',
        quote_currency: 'USD',
        classification: 'major',
    };

    it('shows the convention with a sample rate at its precision', () => {
        const html = render('/refdata/currency-pairs/EUR%2FUSD', (client) => {
            client.setQueryData(['records', 'currency-pairs', 'key', 'EUR/USD'], pair);
            client.setQueryData(['records', 'currency-pair-conventions', 'key', 'EUR/USD'], {
                version: 1,
                pair_code: 'EUR/USD',
                pip_factor: 0.0001,
                tick_size: 1,
                decimal_places: 4,
                spot_relative: true,
                end_of_month: false,
            });
            client.setQueryData(['my-access'], accessOf(['*']));
        });
        expect(html).toContain('EUR/USD');
        expect(html).toContain('1.0842');
        expect(html).toContain('href="/refdata/currencies/USD"');
        expect(html).toContain('>Calendars<');
    });

    it('says when a pair has no convention', () => {
        const html = render('/refdata/currency-pairs/EUR%2FUSD', (client) => {
            client.setQueryData(['records', 'currency-pairs', 'key', 'EUR/USD'], pair);
            client.setQueryData(['records', 'currency-pair-conventions', 'key', 'EUR/USD'], null);
            client.setQueryData(['my-access'], accessOf(['*']));
        });
        expect(html).toContain('This pair has no convention');
    });
});

describe('the reasons a write offers', () => {
    const reasons = [
        { code: 'common.non_material_update' },
        { code: 'common.rectification' },
        { code: 'common.data_correction' },
    ];

    it('refuses a touch for a change, and anything but a touch for no change', () => {
        expect(reasonsFor(reasons, 'amend', true).map((reason) => reason.code)).toEqual([
            'common.rectification',
            'common.data_correction',
        ]);
        expect(reasonsFor(reasons, 'amend', false).map((reason) => reason.code)).toEqual([
            'common.non_material_update',
        ]);
        expect(reasonsFor(reasons, 'delete', true)).toHaveLength(3);
    });
});

describe('a relative time', () => {
    it("says how long ago, in the person's language", () => {
        const now = new Date('2026-10-05T12:00:00Z');
        expect(relativeTime(parseTimestamp('2026-10-05T10:00:00Z'), now, 'en')).toBe('2 hours ago');
        expect(relativeTime(parseTimestamp('2026-10-04T12:00:00Z'), now, 'en')).toBe('yesterday');
    });
});

describe('what a revert would change', () => {
    const specs: readonly FieldSpec[] = [
        { field: 'short_code', history: 'Short Code', kind: { kind: 'text' } },
        { field: 'full_name', history: 'Full Name', kind: { kind: 'text' } },
    ];
    const row: RecordRow = { version: 3, short_code: 'ACME', full_name: 'Acme Holdings' };
    const older = (name: string): HistoryVersion => ({
        version: 1,
        modifiedBy: 'ana',
        recordedAt: '2026-10-01T10:00:00Z',
        fields: [
            { name: 'Short Code', value: 'ACME' },
            { name: 'Full Name', value: name },
        ],
        changes: [],
    });
    const label = (key: string): string => key;

    it('lists the fields whose value differs, from what they hold now to what they would hold', () => {
        expect(revertChanges(label, specs, row, older('Acme Limited'))).toEqual([
            { label: 'refdata.fields.full_name', from: 'Acme Holdings', to: 'Acme Limited' },
        ]);
    });

    it('lists nothing when the older version holds the same values', () => {
        expect(revertChanges(label, specs, row, older('Acme Holdings'))).toEqual([]);
    });
});

describe('the extra details of a record', () => {
    const draw = (extra: readonly (readonly [string, string, string?])[]): string =>
        renderToStaticMarkup(
            <TranslationProvider>
                <RecordDetails specs={[]} row={euro} extra={extra} />
            </TranslationProvider>,
        );

    it('gives a label a tooltip and marks it when the detail has a hint', () => {
        const html = draw([['Target', 'x', 'Where it writes']]);
        expect(html).toContain('tabindex="0"');
        expect(html).toContain('role="tooltip"');
        expect(html).toContain('Where it writes');
        expect(html).toContain('cursor-help');
        expect(html).toContain('decoration-dotted');
    });

    it('leaves a label with no hint plain', () => {
        const html = draw([['Target', 'x']]);
        expect(html).not.toContain('role="tooltip"');
        expect(html).not.toContain('cursor-help');
    });
});

describe('a field the screen draws itself', () => {
    const iso = CURRENCY_FIELDS.find((spec) => spec.field === 'name') as FieldSpec;
    const draw = (drawn?: Readonly<Record<string, ReactNode>>): string =>
        renderToStaticMarkup(
            <TranslationProvider>
                <RecordDetails
                    specs={[iso]}
                    row={euro}
                    {...(drawn === undefined ? {} : { drawn })}
                />
            </TranslationProvider>,
        );

    it('draws what the screen gives in place of the plain value', () => {
        const html = draw({ name: <a href="/feed">Euro feed</a> });
        expect(html).toContain('<a href="/feed">Euro feed</a>');
    });

    it('draws the plain value when the screen gives nothing for the field', () => {
        expect(draw({})).toContain('Euro');
        expect(draw()).toContain('Euro');
        expect(draw({})).not.toContain('<a ');
    });
});

describe('a classified value', () => {
    const MAJOR: ClassificationRow = {
        code: 'major',
        name: 'Major',
        description: 'The most traded pairs',
        displayOrder: 1,
        version: 1,
        modifiedBy: 'priya',
        recordedAt: '2026-10-04T09:05:00Z',
        reasonCode: 'system.initial_load',
        commentary: 'Seeded',
        labelCode: null,
    };

    function draw(code: string): string {
        const client = new QueryClient({ defaultOptions: { queries: { retry: false } } });
        client.setQueryData(['labels'], { labels: [], domains: {} });
        client.setQueryData(['classifications', 'pair-class'], [MAJOR]);
        return renderToStaticMarkup(
            <QueryClientProvider client={client}>
                <MemoryRouter>
                    <ClassifiedValue list="pair-class" code={code} />
                </MemoryRouter>
            </QueryClientProvider>,
        );
    }

    it('links a code the list holds to the page of its classification', () => {
        const html = draw('major');
        expect(html).toContain('href="/refdata/classifications/pair-class/major"');
        expect(html).toContain('Major');
    });

    it('leaves a code the list does not hold as plain text, so the gap shows', () => {
        expect(draw('unheard')).toBe('unheard');
    });
});

describe('offeredRecords', () => {
    const rows = [
        { id: 'a', provider_code: 'bloomberg', surface_kind: 'fx' },
        { id: 'b', provider_code: 'bloomberg', surface_kind: 'swaption' },
    ];

    it('offers only the rows that hold every named field value', () => {
        expect(offeredRecords(rows, { surface_kind: 'fx' }).map((row) => row.id)).toEqual(['a']);
    });

    it('offers every row when the picker names no field', () => {
        expect(offeredRecords(rows)).toHaveLength(2);
    });
});
