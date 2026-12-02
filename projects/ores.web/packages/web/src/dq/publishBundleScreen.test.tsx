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
import { MemoryRouter, Route, Routes } from 'react-router';
import { describe, expect, it } from 'vitest';
import type { AccountAccess } from '@ores/wire-protocol/browser';
import { TranslationProvider } from '../i18n/Provider.js';
import { SessionProvider } from '../session/SessionProvider.js';
import { PublishBundlePage } from './PublishBundlePage.js';

/**
 * The publish rail, called the way a person reaches it: the plan in the query
 * cache, drawn as the five steps a run walks, each of them stating what it can.
 *
 * The steps are addressed by the query string, because that is how a link
 * reopens the step it names, so each test enters the screen at the step it is
 * about and reads the same page.
 */

const INSTANCE = '0f5d3d2c-1f6a-4a4b-9b0e-7a2f5f0f9c11';

function entry(overrides: Record<string, unknown> = {}) {
    return {
        position: 1,
        dataset_code: 'iso.currencies',
        dataset_name: 'Currencies',
        artefact_type: 'currencies',
        target_subject: 'refdata.v1.ops.publish_currencies_from_dq',
        is_member: true,
        optional: false,
        has_dataset: true,
        has_artefact_type: true,
        staged_count: 160,
        in_run: true,
        ...overrides,
    };
}

const PLAN = {
    success: true,
    error_message: '',
    level: 'world',
    entries: [
        entry(),
        entry({
            position: 2,
            dataset_code: 'iso.coding_schemes',
            dataset_name: 'Coding schemes',
            artefact_type: 'coding_schemes',
            target_subject: 'dq.v1.ops.publish_coding_schemes_from_dq',
            is_member: false,
            staged_count: 12,
        }),
        entry({
            position: 0,
            dataset_code: 'lei.parties',
            dataset_name: 'LEI parties',
            optional: true,
            staged_count: 1200,
            in_run: false,
        }),
        entry({
            position: 0,
            dataset_code: 'refdata.calendars',
            dataset_name: 'Calendars',
            has_dataset: false,
            has_artefact_type: false,
            target_subject: '',
            staged_count: 0,
            in_run: false,
        }),
    ],
};

const BUNDLES = [
    {
        code: 'world',
        name: 'World reference data',
        description: '',
        level: 'world',
        dataset_count: 4,
        caller_may_publish: true,
        members: [],
    },
];

function step(name: string, status: string, error = '') {
    return {
        id: `${name}-id`,
        name,
        label: '',
        description: '',
        status,
        step_index: 0,
        created_at: '2026-12-01 10:00:00.000Z',
        started_at: '2026-12-01 10:00:00.000Z',
        completed_at: status === 'in_progress' ? null : '2026-12-01 10:00:01.000Z',
        error,
        result_json: '',
        log: [],
        progress: '',
        progress_done: null,
        progress_total: null,
    };
}

function access(codes: string[]): AccountAccess {
    return {
        roles: [
            {
                roleId: '33333333-3333-3333-3333-333333333333' as AccountAccess['roles'][number]['roleId'],
                name: 'Operations',
                description: '',
                permissionCodes: codes,
                givenBy: 'priya',
                givenAt: '2026-10-04',
                reasonCode: 'access.new_joiner',
                commentary: '',
            },
        ],
    };
}

function render(path: string, extra: Record<string, unknown> = {}): string {
    const client = new QueryClient({ defaultOptions: { queries: { retry: false } } });
    client.setQueryData(['my-access'], access(['dq::datasets:write']));
    client.setQueryData(['dq-roster', ''], BUNDLES);
    client.setQueryData(['dq-plan', 'world', ''], PLAN);
    for (const [key, value] of Object.entries(extra)) {
        client.setQueryData(key.split('|'), value);
    }
    return renderToStaticMarkup(
        <QueryClientProvider client={client}>
            <TranslationProvider>
                <SessionProvider>
                    <MemoryRouter initialEntries={[path]}>
                        <Routes>
                            <Route
                                path="/data-quality/publish/:code"
                                element={<PublishBundlePage />}
                            />
                        </Routes>
                    </MemoryRouter>
                </SessionProvider>
            </TranslationProvider>
        </QueryClientProvider>,
    );
}

describe('the publish screen', () => {
    it('draws the five steps of the rail, with the one in view marked', () => {
        const html = render('/data-quality/publish/world');

        expect(html).toContain('The contents');
        expect(html).toContain('The options');
        expect(html).toContain('Readiness');
        expect(html).toContain('The run');
        expect(html).toContain('The receipt');
        expect(html).toContain('Publish world');
    });

    it('lists the run in the order the closure dispatches it, and says so', () => {
        const html = render('/data-quality/publish/world');

        // The run's order is the closure's and not the bundle's: a dataset the
        // bundle does not list is dispatched as part of it.
        expect(html).toContain('Needed by a member');
        expect(html).toContain('In the bundle');
        expect(html).toContain('World reference data');
        expect(html).toContain('The order is the dependency closure');
        // A run of 28 steps needs narrowing to find one dataset in it.
        expect(html).toContain('Filter datasets by code, name, artefact type or subject');
    });

    it('states what the server can answer about readiness, and says what it cannot', () => {
        const html = render('/data-quality/publish/world?step=readiness');

        expect(html).toContain('Metadata complete');
        expect(html).toContain('No dataset row');
        // A member nobody opted in to is not a member that cannot run, and the
        // screen states the difference.
        expect(html).toContain('no target service answers a dry run');
        expect(html).toContain('2 of 4 datasets would run.');
    });

    it('offers the three modes and the optional members, and states the target', () => {
        const html = render('/data-quality/publish/world?step=options');

        expect(html).toContain('Upsert');
        expect(html).toContain('Insert only');
        expect(html).toContain('Replace all');
        expect(html).toContain('lei.parties');
        // The target is read from the level: a control would offer a choice the
        // model does not have.
        expect(html).toContain('The system tenant');
        expect(html).toContain('Only the system tenant may publish it.');
    });

    it('draws a halted run as halted, with the steps before it left published', () => {
        const html = render(`/data-quality/publish/world?step=run&instance=${INSTANCE}`, {
            [`dq-run|${INSTANCE}`]: {
                success: true,
                message: '',
                status: 'failed',
                error: '',
                step_count: 2,
                steps: [
                    step('iso.currencies', 'completed'),
                    step('iso.coding_schemes', 'failed', 'no target subject'),
                ],
            },
        });

        expect(html).toContain('iso.currencies');
        expect(html).toContain('iso.coding_schemes');
        expect(html).toContain('The run halted at iso.coding_schemes.');
        expect(html).toContain('there is no compensation step');
        expect(html).not.toContain('The run completed.');
    });

    it('draws the receipt from the run’s own log rows', () => {
        const html = render(`/data-quality/publish/world?step=receipt&instance=${INSTANCE}`, {
            [`dq-receipt|${INSTANCE}`]: [
                {
                    dataset_code: 'iso.currencies',
                    instance_id: INSTANCE,
                    published_at: '2026-12-01 10:00:01.000Z',
                    published_by: 'tenant_admin@acme_corporation',
                    mode: 'upsert',
                    target_table: 'ores_refdata_currencies_tbl',
                    records_inserted: 155,
                    records_updated: 5,
                    records_skipped: 0,
                    records_deleted: 0,
                    outcome: 'published',
                    messages: '[]',
                },
            ],
        });

        expect(html).toContain('iso.currencies');
        expect(html).toContain('155');
        expect(html).toContain('Published');
        expect(html).toContain('Run by tenant_admin@acme_corporation');
    });

    it('says when a run wrote no log row rather than drawing an empty table', () => {
        const html = render(`/data-quality/publish/world?step=receipt&instance=${INSTANCE}`, {
            [`dq-receipt|${INSTANCE}`]: [],
        });

        expect(html).toContain('This run wrote no log row.');
    });
});
