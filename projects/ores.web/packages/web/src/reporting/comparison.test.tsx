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
import { MemoryRouter, Route, Routes } from 'react-router';
import type {
    ReportRunDetailView,
    RunComparisonRowView,
    RunComparisonView,
} from '@ores/wire-protocol/browser';
import { TranslationProvider } from '../i18n/Provider.js';
import { ReportRunPage, reportRunKey } from './ReportRunPage.js';
import { toleranceOf } from './RunComparisonPanel.js';
import {
    bySize,
    formatChange,
    formatPct,
    partsOf,
    qualifierOf,
    sideValue,
} from './comparisonModel.js';

/**
 * The comparison of a diff composite. What is checked is what a reader relies
 * on: the run opens on its comparison, each side names its engine and its cut,
 * the largest change comes first, a key in one run only and a trade that failed
 * in one run only are kept apart from the figures, and two runs that read
 * different inputs are not compared at all.
 */

const COMPOSITE = '11111111-1111-4111-8111-111111111111';
const BASELINE = '22222222-2222-4222-8222-222222222222';
const CANDIDATE = '33333333-3333-4333-8333-333333333333';

const row = (over: Partial<RunComparisonRowView>): RunComparisonRowView => ({
    section: 'result',
    group_key: '',
    store: 'metric',
    family: 'npv_report',
    measure: 'NPV',
    currency: 'USD',
    scenario: '',
    factor: '',
    detail: '',
    baseline_value: 100,
    candidate_value: 100,
    baseline_text: null,
    candidate_text: null,
    change: 0,
    change_pct: 0,
    moved: 0,
    unchanged: 1,
    baseline_only: 0,
    candidate_only: 0,
    ...over,
});

const run = (over: Partial<ReportRunDetailView>): ReportRunDetailView => ({
    id: COMPOSITE,
    name: 'Engine diff',
    description: '',
    definition_id: '44444444-4444-4444-8444-444444444444',
    definition_name: 'Engine diff',
    party_id: '55555555-5555-4555-8555-555555555555',
    party_name: 'Acme',
    kind: 'production',
    state_name: 'completed',
    health: 'completed clean',
    output_message: '',
    output_storage_key: '',
    started_at: '2026-12-16T22:00:00.000000Z',
    completed_at: '2026-12-16T22:10:00.000000Z',
    duration_ms: 600000,
    priced_at: null,
    price_note: '',
    batch_id: null,
    modified_by: 'scheduler',
    recorded_at: '2026-12-16T22:00:00.000000Z',
    report_type: 'diff',
    parent_id: null,
    member_role: null,
    engine_version: null,
    cut_id: null,
    cut_label: null,
    cut_timepoint: null,
    ...over,
});

describe('the parts of a comparison', () => {
    it('puts the largest change first, whatever its sign, and a row with no change last', () => {
        const rows = [
            row({ currency: 'GBP', change: 5 }),
            row({ currency: 'CHF', change: -410 }),
            row({ currency: 'CZK', change: null }),
            row({ currency: 'CAD', change: 119 }),
        ];
        expect([...rows].sort(bySize).map((one) => one.currency)).toEqual([
            'CHF',
            'CAD',
            'GBP',
            'CZK',
        ]);
    });

    it('keeps a key in one run only and a trade that failed in one run only out of the figures', () => {
        const parts = partsOf([
            row({ change: 1 }),
            row({ section: 'execution', family: 'runtimes', change: -2 }),
            row({ section: 'baseline_only', group_key: 'T3' }),
            row({ section: 'candidate_only', group_key: 'T4' }),
            row({ section: 'family_one_run_only', family: 'cashflow' }),
            row({ section: 'failed_candidate_only', group_key: 'T9', detail: 'no curve' }),
        ]);
        expect(parts.result).toHaveLength(1);
        expect(parts.execution).toHaveLength(1);
        expect(parts.oneRun.map((one) => one.section)).toEqual([
            'baseline_only',
            'candidate_only',
            'family_one_run_only',
        ]);
        expect(parts.failed.map((one) => one.group_key)).toEqual(['T9']);
    });

    it('states a change with its sign and a relative change as a percentage', () => {
        expect(formatChange(1234.5)).toBe('+1,234.5');
        expect(formatChange(-0.25)).toBe('-0.25');
        expect(formatChange(null)).toBe('');
        expect(formatPct(-5.4628)).toBe('-5.46%');
        expect(formatPct(null)).toBe('');
    });

    it('states a text where a side holds no figure, and joins the qualifiers that are stated', () => {
        expect(sideValue(null, 'Swap')).toBe('Swap');
        expect(sideValue(2, 'Swap')).toBe('2');
        expect(qualifierOf(row({ scenario: 'up', detail: '3/1' }))).toBe('up · 3/1');
    });

    it('reads a tolerance at or above zero, and refuses one that is not a finite figure', () => {
        expect(toleranceOf(null)).toBe(0);
        expect(toleranceOf('0.01')).toBe(0.01);
        expect(toleranceOf('-1')).toBeNull();
        expect(toleranceOf('Infinity')).toBeNull();
        expect(toleranceOf('abc')).toBeNull();
    });
});

describe('the comparison page of a diff composite', () => {
    function renderPage(comparison: RunComparisonView, address = ''): string {
        const client = new QueryClient({ defaultOptions: { queries: { retry: false } } });
        client.setQueryData(reportRunKey(COMPOSITE), run({}));
        client.setQueryData(
            reportRunKey(BASELINE),
            run({
                id: BASELINE,
                name: 'DV01 on 1.8.17',
                report_type: 'npv',
                parent_id: COMPOSITE,
                member_role: 'baseline',
                engine_version: '1.8.17.0',
                cut_id: '66666666-6666-4666-8666-666666666666',
                cut_label: 'London close',
            }),
        );
        client.setQueryData(
            reportRunKey(CANDIDATE),
            run({
                id: CANDIDATE,
                name: 'DV01 on 1.8.18',
                report_type: 'npv',
                parent_id: COMPOSITE,
                member_role: 'candidate',
                engine_version: '1.8.18.0',
                cut_id: '66666666-6666-4666-8666-666666666666',
                cut_label: 'London close',
            }),
        );
        client.setQueryData(
            ['reporting-run-comparison', COMPOSITE, 'measure', 0, true],
            comparison,
        );
        return renderToStaticMarkup(
            <QueryClientProvider client={client}>
                <TranslationProvider>
                    <MemoryRouter initialEntries={[`/reporting/runs/${COMPOSITE}${address}`]}>
                        <Routes>
                            <Route path="/reporting/runs/:id" element={<ReportRunPage />} />
                        </Routes>
                    </MemoryRouter>
                </TranslationProvider>
            </QueryClientProvider>,
        );
    }

    const answered = (over: Partial<RunComparisonView>): RunComparisonView => ({
        result: { outcome: 'ok', code: '', message: '' },
        baseline_id: BASELINE,
        candidate_id: CANDIDATE,
        differences: [],
        rows: [row({ change: -410, change_pct: -5.46, currency: 'CHF' })],
        names: {},
        ...over,
    });

    it('opens on the comparison, naming each side with the engine it ran on and the cut it read', () => {
        const html = renderPage(answered({}));
        expect(html).toMatch(/aria-selected="true"[^>]*>Comparison</);
        expect(html).toContain('DV01 on 1.8.17');
        expect(html).toContain('1.8.17.0');
        expect(html).toContain('DV01 on 1.8.18');
        expect(html).toContain('1.8.18.0');
        expect(html).toContain('London close');
        expect(html).toContain(`href="/reporting/runs/${BASELINE}"`);
    });

    it('says when every key is in both runs and no trade failed in one run only', () => {
        const html = renderPage(answered({}));
        expect(html).toContain('In one run only');
        expect(html).toContain('Every key is in both runs.');
        expect(html).toContain('No trade failed in one run only.');
    });

    it('does not compare two runs that read different inputs, and says why', () => {
        const html = renderPage(
            answered({
                result: { outcome: 'invalid', code: 'inputs_differ', message: '' },
                differences: [{ input: 'trade', subject: 'T1', baseline: '1', candidate: '2' }],
                rows: [],
            }),
        );
        expect(html).toContain('The two runs read different inputs');
        expect(html).not.toContain('Every key is in both runs.');
    });

    it('offers only the tabs a composite has', () => {
        const html = renderPage(answered({}));
        expect(html).not.toContain('>Left out<');
        expect(html).not.toContain('>Downloads<');
    });
});
