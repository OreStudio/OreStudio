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
import { QueryClient, QueryClientProvider } from '@tanstack/react-query';
import { MemoryRouter } from 'react-router';
import type { ClassifiedDifferenceView, ComparisonSignoffView } from '@ores/wire-protocol/browser';
import { TranslationProvider } from '../i18n/Provider.js';
import { byClass, ComparisonClassification } from './ComparisonClassification.js';

/**
 * A comparison read against the candidate engine's expected changes. What is
 * checked is what a signer relies on: the unexpected differences open first,
 * each class states its count, a change that did not happen is listed, and the
 * sign-off can be asked for only while no request waits.
 */

const COMPOSITE = '11111111-1111-4111-8111-111111111111';

const difference = (over: Partial<ClassifiedDifferenceView>): ClassifiedDifferenceView => ({
    class_code: 'unexpected',
    expected_change_id: null,
    difference: 'moved',
    family: 'npv_report',
    measure: 'NPV',
    trade_type: 'FxForward',
    subject_id: 'FXFWD_1',
    currency: 'USD',
    scenario: '',
    factor: '',
    detail: '',
    baseline_value: 100,
    candidate_value: 90,
    change: -10,
    description: '',
    ...over,
});

const signoff = (over: Partial<ComparisonSignoffView>): ComparisonSignoffView => ({
    request_id: '77777777-7777-4777-8777-777777777777',
    expected: 3,
    unexpected: 1,
    missing: 0,
    raised_by: 'tenant_admin',
    raised_at: '2026-12-16T22:00:00.000000Z',
    state: 'waiting',
    reason: 'Ready',
    ...over,
});

const ROWS: ClassifiedDifferenceView[] = [
    difference({}),
    difference({
        class_code: 'expected',
        expected_change_id: 'e1',
        trade_type: 'Swaption',
        subject_id: 'SWPTN_1',
        description: 'A swaption straddle takes the full premium.',
    }),
    difference({
        class_code: 'expected_missing',
        expected_change_id: 'e2',
        difference: 'new',
        family: 'xva_report',
        measure: 'AllocatedFBA',
        trade_type: '',
        subject_id: '',
        change: null,
        description: 'The XVA report gains the AllocatedFBA column.',
    }),
];

function render(signoffs: ComparisonSignoffView[]): string {
    const client = new QueryClient({ defaultOptions: { queries: { retry: false } } });
    client.setQueryData(['reporting-run-classification', COMPOSITE, 0], ROWS);
    client.setQueryData(['reporting-run-comparison-signoffs', COMPOSITE], signoffs);
    return renderToStaticMarkup(
        <QueryClientProvider client={client}>
            <TranslationProvider>
                <MemoryRouter>
                    <ComparisonClassification runId={COMPOSITE} tolerance={0} />
                </MemoryRouter>
            </TranslationProvider>
        </QueryClientProvider>,
    );
}

describe('the classes of a comparison', () => {
    it('sorts each difference into its class and keeps the order given', () => {
        const groups = byClass([...ROWS, difference({ subject_id: 'FXFWD_2' })]);
        expect(groups.unexpected.map((one) => one.subject_id)).toEqual(['FXFWD_1', 'FXFWD_2']);
        expect(groups.expected.map((one) => one.subject_id)).toEqual(['SWPTN_1']);
        expect(groups.expected_missing.map((one) => one.measure)).toEqual(['AllocatedFBA']);
    });
});

describe('the expected changes section', () => {
    it('states the count of each class and opens on the unexpected differences', () => {
        const html = render([]);
        expect(html).toContain('1 unexpected');
        expect(html).toContain('1 expected');
        expect(html).toContain('1 expected but missing');
        expect(html).toMatch(/aria-selected="true"[^>]*>.*1 unexpected/);
        expect(html).toContain('>Trade type</th>');
        expect(html).not.toContain('>Expected change</th>');
    });

    it('offers the sign-off, and says the unexpected differences need a reason', () => {
        const html = render([]);
        expect(html).toContain('Nobody has asked for this comparison to be signed off.');
        expect(html).toContain('1 differences are unexpected.');
        expect(html).toContain('Ask for sign-off');
    });

    it('does not offer a second sign-off while one waits', () => {
        const html = render([signoff({})]);
        expect(html).toContain('Waiting');
        expect(html).toContain('3 expected, 1 unexpected, 0 missing');
        expect(html).not.toContain('Ask for sign-off');
    });

    it('offers the sign-off again once a request was refused', () => {
        const html = render([signoff({ state: 'refused' })]);
        expect(html).toContain('Refused');
        expect(html).toContain('Ask for sign-off');
    });
});
