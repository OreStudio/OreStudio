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

import { QueryClient, QueryClientProvider } from '@tanstack/react-query';
import { renderToStaticMarkup } from 'react-dom/server';
import { MemoryRouter } from 'react-router';
import { describe, expect, it } from 'vitest';
import type { PartyFixing } from '../api/client.js';
import { TranslationProvider } from '../i18n/Provider.js';
import { FixingsManagerPage } from './FixingsManagerPage.js';
import {
    approvedByPolicy,
    assetClassesOf,
    assetClassName,
    canWithdraw,
    filtered,
    groupOf,
    isDecimal,
    waitingByClass,
} from './fixingsManager.js';

/**
 * The fixings manager, from doc/prototypes/operations/fixings-manager.org.
 *
 * What is checked is what the prototype argues: a row is a statement with the
 * server's state; the page splits by asset class and names no class itself; a
 * fixing in force offers the withdrawal and no other does; a fixing a rule
 * approved without a person says so; and the platform's value stands beside
 * the party's, with a day the platform does not hold said in words.
 */

const SOFR = 'oresmd://ir/USD?type=fixing&index=ois&name=SOFR&tenor=1M';
const BRL = 'oresmd://fx/USD?type=fixing&index=fx&source=WMR&ccy=BRL';

function fixing(overrides: Partial<PartyFixing>): PartyFixing {
    return {
        request_id: 'aaaaaaaa-aaaa-4aaa-8aaa-aaaaaaaa0001',
        party_id: '3f1e2d4c-0000-4000-8000-000000000010',
        oresmd_uri: SOFR,
        asset_class: 'ir',
        fixing_date: '2026-12-02',
        value: '0.0395',
        reason_code: 'fixing.contractual_fallback',
        explanation: 'The confirmation names this value.',
        stated_by: 'p.nakamura',
        stated_at: '2026-12-07T11:20:00Z',
        state: 'in_force',
        authorised_at: '2026-12-07T11:40:00Z',
        withdrawal: { request_id: '', state: '' },
        platform_value: '0.039441',
        auto_approval_code: '',
        platform_reason: '',
        ...overrides,
    };
}

const IN_FORCE = fixing({});
const OVERRIDDEN = fixing({
    request_id: 'aaaaaaaa-aaaa-4aaa-8aaa-aaaaaaaa0002',
    value: '0.03948',
    state: 'overridden',
});
const WAITING_FX = fixing({
    request_id: 'aaaaaaaa-aaaa-4aaa-8aaa-aaaaaaaa0003',
    oresmd_uri: BRL,
    asset_class: 'fx',
    fixing_date: '2026-12-03',
    value: '5.405',
    stated_by: 'k.adeyemi',
    state: 'waiting',
    authorised_at: null,
    platform_value: '',
});
const WITHDRAWAL_WAITS = fixing({
    request_id: 'aaaaaaaa-aaaa-4aaa-8aaa-aaaaaaaa0004',
    fixing_date: '2026-12-01',
    withdrawal: { request_id: 'bbbbbbbb-bbbb-4bbb-8bbb-bbbbbbbb0001', state: 'waiting' },
});
const BY_POLICY = fixing({
    request_id: 'aaaaaaaa-aaaa-4aaa-8aaa-aaaaaaaa0005',
    fixing_date: '2026-11-30',
    auto_approval_code: 'tenant',
});
const ALL = [IN_FORCE, OVERRIDDEN, WAITING_FX, WITHDRAWAL_WAITS, BY_POLICY];

describe('what the fixings manager works out', () => {
    it('groups the server’s states for the filter', () => {
        expect(groupOf(WAITING_FX)).toBe('waiting');
        expect(groupOf(fixing({ state: 'held' }))).toBe('waiting');
        expect(groupOf(IN_FORCE)).toBe('in_force');
        for (const state of ['overridden', 'out_of_force', 'declined', 'withdrawn', 'expired']) {
            expect(groupOf(fixing({ state }))).toBe('ended');
        }
    });

    it('offers the withdrawal for a fixing in force, and not while one waits', () => {
        expect(canWithdraw(IN_FORCE)).toBe(true);
        expect(canWithdraw(WITHDRAWAL_WAITS)).toBe(false);
        expect(canWithdraw(OVERRIDDEN)).toBe(false);
        expect(canWithdraw(WAITING_FX)).toBe(false);
    });

    it('counts each request that waits once, per asset class', () => {
        const counts = waitingByClass(ALL);
        expect(counts.get('fx')).toBe(1);
        // The fixing in force whose withdrawal waits is the one request of the class.
        expect(counts.get('ir')).toBe(1);
    });

    it('offers every class the fixings and the series hold, and names none itself', () => {
        expect(assetClassesOf(ALL, [])).toEqual(['fx', 'ir']);
        expect(
            assetClassesOf([], ['oresmd://commodity/XAU?type=fixing', 'oresmd://inflation/EUR']),
        ).toEqual(['commodity', 'inflation']);
        expect(assetClassName('ir')).toBe('IR');
        expect(assetClassName('commodity')).toBe('Commodity');
    });

    it('says a fixing was approved by policy only once a rule has approved it', () => {
        expect(approvedByPolicy(BY_POLICY)).toBe(true);
        expect(approvedByPolicy(IN_FORCE)).toBe(false);
    });

    it('finds a row by its label, its person and its day', () => {
        const labelOf = (uri: string) => (uri === BRL ? 'USD/BRL' : 'USD SOFR 1M');
        expect(filtered(ALL, 'all', 'brl', labelOf)).toEqual([WAITING_FX]);
        expect(filtered(ALL, 'all', 'adeyemi', labelOf)).toEqual([WAITING_FX]);
        expect(filtered(ALL, 'ended', '', labelOf)).toEqual([OVERRIDDEN]);
        expect(filtered(ALL, 'in_force', '2026-12-01', labelOf)).toEqual([WITHDRAWAL_WAITS]);
    });

    it('takes a decimal number and nothing else for a value', () => {
        expect(isDecimal('0.0425')).toBe(true);
        expect(isDecimal(' -1.5 ')).toBe(true);
        expect(isDecimal('about four')).toBe(false);
        expect(isDecimal('4,25')).toBe(false);
        expect(isDecimal('')).toBe(false);
    });
});

const SERIES = [
    { oresmd_uri: SOFR, index_label: 'USD SOFR 1M' },
    { oresmd_uri: BRL, index_label: 'USD/BRL' },
];

function render(
    fixings: readonly PartyFixing[],
    path = '/operations/fixings-manager',
    series: readonly { oresmd_uri: string; index_label: string }[] = SERIES,
): string {
    const client = new QueryClient({ defaultOptions: { queries: { retry: false } } });
    client.setQueryData(['party-fixings'], fixings);
    client.setQueryData(['fixing-observations', '', '', ''], series);
    client.setQueryData(
        ['fixing-reasons', 'all'],
        [
            {
                code: 'fixing.contractual_fallback',
                description: 'The terms name a fallback for the day',
            },
        ],
    );
    return renderToStaticMarkup(
        <QueryClientProvider client={client}>
            <TranslationProvider>
                <MemoryRouter initialEntries={[path]}>
                    <FixingsManagerPage />
                </MemoryRouter>
            </TranslationProvider>
        </QueryClientProvider>,
    );
}

describe('the fixings manager page', () => {
    it('lists each statement with its state and the platform’s value beside it', () => {
        const html = render(ALL);

        expect(html).toContain('USD SOFR 1M');
        expect(html).toContain('0.0395');
        expect(html).toContain('0.039441');
        expect(html).toContain('In force');
        expect(html).toContain('Overridden');
        expect(html).toContain('Waits on a second person');
        expect(html).toContain('The terms name a fallback for the day');
        // The FX day is one the platform does not hold, and the row says so.
        expect(html).toContain('no day');
    });

    it('says a day has no platform value because the party subscribes to no source of it', () => {
        const html = render([
            fixing({ platform_value: '', platform_reason: 'not_subscribed' }),
        ]);

        expect(html).toContain('no subscription to a source');
        expect(html).not.toContain('no day');
    });

    it('says a day has no platform value because it precedes the subscription', () => {
        const html = render([
            fixing({ platform_value: '', platform_reason: 'before_subscription' }),
        ]);

        expect(html).toContain('before the subscription started');
        expect(html).not.toContain('no day');
    });

    it('offers All asset classes and one choice per class, and counts what waits by class', () => {
        const html = render(ALL);

        expect(html).toContain('All asset classes');
        expect(html).toContain('>FX</button>');
        expect(html).toContain('>IR</button>');
        expect(html).toContain('2 requests wait on a second person: 1 FX, 1 IR.');
    });

    it('narrows the list to the class the address names', () => {
        const html = render(ALL, '/operations/fixings-manager?class=fx');

        expect(html).toContain('USD/BRL');
        expect(html).not.toContain('USD SOFR 1M');
        // The count is the party's and not one desk's.
        expect(html).toContain('1 FX, 1 IR');
    });

    it('says a fixing a rule approved was not read by a second person', () => {
        const html = render([BY_POLICY]);

        expect(html).toContain('In force, by the tenant&#x27;s policy');
    });

    it('offers the withdrawal on a fixing in force, and shows the one that waits instead', () => {
        expect(render([IN_FORCE])).toContain('>Withdraw</button>');
        expect(render([OVERRIDDEN])).not.toContain('>Withdraw</button>');

        const waits = render([WITHDRAWAL_WAITS]);
        expect(waits).not.toContain('>Withdraw</button>');
        expect(waits).toContain('A withdrawal waits on a second person');
        expect(waits).toContain('/requests/bbbbbbbb-bbbb-4bbb-8bbb-bbbbbbbb0001');
    });

    it('opens the request of each row, and offers no act on the platform’s value', () => {
        const html = render([IN_FORCE]);

        expect(html).toContain('/requests/aaaaaaaa-aaaa-4aaa-8aaa-aaaaaaaa0001');
        expect(html).toContain('This page reads it and never changes it.');
    });

    it('names a fixing by its address for a person who may not read the series', () => {
        const html = render(ALL, '/operations/fixings-manager', []);

        expect(html).toContain('index=ois&amp;name=SOFR');
        expect(html).not.toContain('USD SOFR 1M');
        expect(html).toContain('>FX</button>');
        expect(html).toContain('>IR</button>');
    });

    it('says in words that a party stated nothing', () => {
        const html = render([]);

        expect(html).toContain('This party stated no fixing.');
        expect(html).not.toContain('<table');
    });
});
