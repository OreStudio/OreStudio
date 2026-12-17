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
import type { ReactNode } from 'react';
import { renderToStaticMarkup } from 'react-dom/server';
import { MemoryRouter, Route, Routes } from 'react-router';
import { describe, expect, it } from 'vitest';
import type { InboxRequestView } from '@ores/wire-protocol/browser';
import { TranslationProvider } from '../i18n/Provider.js';
import { descriptorFor, DESCRIBED_KINDS, summaryOf } from './kinds.js';
import { RequestPage } from './RequestPage.js';
import { RequestsPage } from './RequestsPage.js';
import { createTranslator } from '../i18n/translate.js';
import { enFlat } from '../i18n/locales/en.js';

/**
 * The fixing a party fixing request carries, in the queue and on its own page.
 *
 * A decider authorises a value that settles a party's trades, so the request
 * must state the fixing, the day, the value, the platform's value of the same
 * day and what the day reads now. A withdrawal is about the same fixing and
 * does the opposite, so its page must not read like a statement's. What is
 * checked here is each of those, and that a subject this reader may not read is
 * said in words.
 */

const REQUEST = 'aaaaaaaa-aaaa-4aaa-8aaa-aaaaaaaaaaaa';
const FIXING = 'oresmd://ir/USD?type=fixing&index=ois&name=SOFR&tenor=1M';
const PARTY = 'ACME Corporation UK plc';

/** A statement's request as a decider reads it, with its fixing. */
function fixingRequest(overrides: Partial<InboxRequestView> = {}): InboxRequestView {
    return {
        id: REQUEST,
        version: 1,
        kindCode: 'marketdata.party_fixing',
        stateCode: 'waiting',
        requestedBy: 'm.oduya',
        requestedAt: '2026-12-07T09:12:00Z',
        reason: 'The curve feed stopped.',
        expiresAt: null,
        roles: [],
        decision: null,
        parts: [],
        subjects: [],
        fixingSubject: {
            fixing_request_id: REQUEST,
            party_id: '3f1e2d4c-0000-4000-8000-000000000010',
            party: PARTY,
            oresmd_uri: FIXING,
            asset_class: 'ir',
            fixing_date: '2026-12-03',
            value: '0.0412',
            reason_code: 'fixing.not_published',
            explanation: 'Taken from the publisher page by hand.',
            stated_by: 'm.oduya',
            state: 'waiting',
            platform_value: null,
            reads_value: null,
            reads_source: null,
            withdrawal_reason_code: null,
            withdrawal_explanation: null,
        },
        ...overrides,
    } as unknown as InboxRequestView;
}

/** A withdrawal's request, about a fixing that is in force. */
function withdrawalRequest(): InboxRequestView {
    const statement = fixingRequest();
    return {
        ...statement,
        kindCode: 'marketdata.party_fixing_withdrawal',
        fixingSubject: {
            ...statement.fixingSubject,
            fixing_request_id: 'bbbbbbbb-bbbb-4bbb-8bbb-bbbbbbbbbbbb',
            state: 'in_force',
            platform_value: '0.0409',
            reads_value: '0.0412',
            reads_source: 'party',
            withdrawal_reason_code: 'fixing.platform_value_arrived',
            withdrawal_explanation: 'The publisher stated the day.',
        },
    } as unknown as InboxRequestView;
}

function render(seed: (client: QueryClient) => void, element: ReactNode, path: string): string {
    const client = new QueryClient({ defaultOptions: { queries: { retry: false } } });
    client.setQueryData(['my-access'], {
        roles: [{ roleId: 'r', permissionCodes: ['iam::roles:assign'] }],
    });
    client.setQueryData(['permissions'], [{ code: '*', description: 'Full access' }]);
    client.setQueryData(['my-requests'], { items: [], total: 0 });
    seed(client);
    return renderToStaticMarkup(
        <QueryClientProvider client={client}>
            <TranslationProvider>
                <MemoryRouter initialEntries={[path]}>
                    <Routes>
                        <Route path="/requests" element={element} />
                        <Route path="/requests/:id" element={element} />
                    </Routes>
                </MemoryRouter>
            </TranslationProvider>
        </QueryClientProvider>,
    );
}

function opened(request: InboxRequestView): string {
    return render(
        (client) => {
            client.setQueryData(['request', REQUEST], request);
            client.setQueryData(['request-changes', REQUEST], { changes: [] });
            client.setQueryData(['request-checks', REQUEST], { lines: [] });
        },
        <RequestPage me="p.nakamura" />,
        `/requests/${REQUEST}`,
    );
}

describe('the party fixing in the requests', () => {
    it('names the kind, the fixing, the party, the day and the value in the row', () => {
        const html = render(
            (client) => {
                client.setQueryData(['request-queue'], {
                    items: [fixingRequest()],
                    total: 1,
                    answered: [],
                });
            },
            <RequestsPage />,
            '/requests',
        );

        expect(html).toContain('marketdata.party_fixing');
        expect(html).toContain('name=SOFR');
        expect(html).toContain(PARTY);
        expect(html).toContain('2026-12-03');
        expect(html).toContain('0.0412');
    });

    it('shows a decider the fixing, that the platform holds no day, and what approval does', () => {
        const html = opened(fixingRequest());

        expect(html).toContain('The fixing this request authorises');
        expect(html).toContain('0.0412');
        expect(html).toContain('The platform holds no value for this day');
        expect(html).toContain('Nothing: no value is in force for the day');
        expect(html).toContain('Taken from the publisher page by hand.');
        expect(html).toContain('fixing.not_published');
        expect(html).toContain(`the trades of ${PARTY} fix at`);
        expect(html).toContain('Authorise the fixing');
        expect(html).not.toContain('leaves force');
    });

    it('draws a withdrawal as taking the fixing out of force, with its own reason', () => {
        const html = opened(withdrawalRequest());

        expect(html).toContain('The fixing this request takes out of force');
        expect(html).toContain('0.0409');
        expect(html).toContain('0.0412, the party&#x27;s own');
        expect(html).toContain('fixing.platform_value_arrived');
        expect(html).toContain('The publisher stated the day.');
        expect(html).toContain('this fixing leaves force');
        expect(html).toContain('Take the fixing out of force');
        expect(html).not.toContain('The fixing this request authorises');
    });

    it('says the read was refused when this account may not read party fixings', () => {
        const html = opened(fixingRequest({ fixingSubject: null, fixingSubjectState: 'refused' }));

        expect(html).toContain('may not read party fixings');
        expect(html).not.toContain('holds no fixing this account can read');
    });

    it('says the read found nothing when no fixing is held for the request', () => {
        const html = opened(fixingRequest({ fixingSubject: null, fixingSubjectState: 'missing' }));

        expect(html).toContain('holds no fixing this account can read');
        expect(html).not.toContain('may not read party fixings');
    });

    it('names each kind apart in the summary', () => {
        const { t } = createTranslator('en', enFlat, enFlat);
        expect(summaryOf(t, fixingRequest())).toBe(`${PARTY} fixes 2026-12-03 at 0.0412`);
        expect(summaryOf(t, withdrawalRequest())).toBe(
            `Take the fixing of 2026-12-03 at 0.0412 out of force for ${PARTY}`,
        );
        // A request whose fixing the reader may not read still names its kind.
        expect(summaryOf(t, fixingRequest({ fixingSubject: null }))).toBe('Party fixing');
    });

    it('describes both kinds, so the screens share one descriptor for each', () => {
        for (const code of ['marketdata.party_fixing', 'marketdata.party_fixing_withdrawal']) {
            expect(DESCRIBED_KINDS).toContain(code);
            expect(descriptorFor(code).wideSubject).toBe(true);
            expect(descriptorFor(code).drawsDelta).toBe(false);
        }
    });
});
