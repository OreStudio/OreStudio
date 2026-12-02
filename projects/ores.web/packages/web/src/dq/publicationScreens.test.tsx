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
import { DqPublicationsPage } from './DqPublicationsPage.js';
import { PublicationRunPage } from './PublicationRunPage.js';
import { PublishStartPage } from './PublishStartPage.js';

/**
 * The history of publishing, the page of one run, and the door a publish starts
 * at. The log has no run table, so the history is the log grouped by instance:
 * these hold the screens to that shape.
 */

const INSTANCE = '0f5d3d2c-1f6a-4a4b-9b0e-7a2f5f0f9c11';

const RUN = {
    instance_id: INSTANCE,
    published_at: '2026-12-01 10:00:08.581Z',
    published_by: 'tenant_admin',
    mode: 'upsert',
    dataset_count: 4,
    records_inserted: 0,
    records_updated: 386,
    records_skipped: 0,
    records_deleted: 0,
    failed_count: 0,
};

const ROW = {
    dataset_code: 'ore.badge_definitions',
    instance_id: INSTANCE,
    published_at: '2026-12-01 10:00:07.825Z',
    published_by: 'tenant_admin',
    mode: 'upsert',
    target_table: 'ores_dq_badges_definitions_tbl',
    records_inserted: 0,
    records_updated: 144,
    records_skipped: 0,
    records_deleted: 0,
    outcome: 'published',
    messages: '[]',
};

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

function render(element: React.ReactNode, path: string, data: [string[], unknown][]): string {
    const client = new QueryClient({ defaultOptions: { queries: { retry: false } } });
    client.setQueryData(['my-access'], access(['dq::datasets:write']));
    for (const [key, value] of data) {
        client.setQueryData(key, value);
    }
    return renderToStaticMarkup(
        <QueryClientProvider client={client}>
            <TranslationProvider>
                <MemoryRouter initialEntries={[path]}>
                    <Routes>
                        <Route path="/data-quality/publications" element={element} />
                        <Route path="/data-quality/publications/:instance" element={element} />
                        <Route path="/data-quality/publish" element={element} />
                    </Routes>
                </MemoryRouter>
            </TranslationProvider>
        </QueryClientProvider>,
    );
}

describe('the publications history', () => {
    it('lists a run as one act, with what its datasets wrote', () => {
        const html = render(<DqPublicationsPage />, '/data-quality/publications', [
            [['dq-runs', 15, 0], { success: true, error_message: '', total: 1, runs: [RUN] }],
        ]);

        expect(html).toContain('2026-12-01 10:00:08.581Z');
        expect(html).toContain('tenant_admin');
        expect(html).toContain('386');
        expect(html).toContain('Complete');
        // The run has an address of its own, and the list names it once.
        expect(html).toContain(`/data-quality/publications/${INSTANCE}`);
    });

    it('names a run that failed rather than leaving it out', () => {
        const html = render(<DqPublicationsPage />, '/data-quality/publications', [
            [
                ['dq-runs', 15, 0],
                {
                    success: true,
                    error_message: '',
                    total: 1,
                    runs: [{ ...RUN, failed_count: 2 }],
                },
            ],
        ]);

        expect(html).toContain('2 failed');
        expect(html).not.toContain('>Complete<');
    });

    it('says a tenant with no history has none, rather than drawing an empty table', () => {
        const html = render(<DqPublicationsPage />, '/data-quality/publications', [
            [['dq-runs', 15, 0], { success: true, error_message: '', total: 0, runs: [] }],
        ]);

        expect(html).toContain('This tenant has published nothing yet.');
    });
});

describe('one run', () => {
    it('states the run and what each dataset it dispatched wrote', () => {
        const html = render(<PublicationRunPage />, `/data-quality/publications/${INSTANCE}`, [
            [['dq-run-of', INSTANCE], { success: true, error_message: '', total: 1, runs: [RUN] }],
            [['dq-receipt', INSTANCE], [ROW]],
        ]);

        expect(html).toContain(INSTANCE);
        expect(html).toContain('4 datasets: 0 inserted, 386 updated, 0 skipped, 0 deleted');
        expect(html).toContain('ore.badge_definitions');
        expect(html).toContain('144');
        // The outcome is an emblem and not a word: a published run is green.
        expect(html).toContain('Published');
        expect(html).toContain('text-up');
        // A dataset's row leads to the dataset, which is where its own history is.
        expect(html).toContain('/data-quality/datasets/ore.badge_definitions');
    });
});

describe('the door a publish starts at', () => {
    it('offers the bundles to run, grouped by the level that decides where they land', () => {
        const html = render(<PublishStartPage />, '/data-quality/publish', [
            [
                ['dq-roster', ''],
                [
                    {
                        code: 'tenant_defaults',
                        name: 'Tenant defaults',
                        description: '',
                        level: 'tenant',
                        dataset_count: 4,
                        caller_may_publish: true,
                        members: [],
                    },
                    {
                        code: 'world',
                        name: 'World reference data',
                        description: '',
                        level: 'world',
                        dataset_count: 40,
                        // The rail is signed in as a tenant, so a world bundle
                        // is not its to publish and the screen says so.
                        caller_may_publish: false,
                        members: [],
                    },
                ],
            ],
        ]);

        expect(html).toContain('The tenant’s own');
        expect(html).toContain('World reference data');
        expect(html).toContain('4 datasets');
        // Choosing a bundle opens the rail that reads its run.
        expect(html).toContain('/data-quality/publish/tenant_defaults');
        // Every bundle is a link to what it carries, so it can be read in a tab
        // of its own while the run is read here.
        expect(html).toContain('/data-quality/coverage?bundle=tenant_defaults');
        expect(html).toContain('/data-quality/coverage?bundle=world');
        // A world bundle is not this tenant's to publish: it states the refusal
        // and offers no run, rather than a run that would be refused later.
        expect(html).toContain('Only the system tenant publishes this bundle');
        expect(html).not.toContain('/data-quality/publish/world');
        // The list is long enough to need narrowing, and the box says what it
        // searches.
        expect(html).toContain('Filter bundles by code or name');
    });
});

describe('the door a publish starts at, for a caller who may only read', () => {
    it('offers no run, because a run is a write', () => {
        const client = new QueryClient({ defaultOptions: { queries: { retry: false } } });
        client.setQueryData(['my-access'], access(['dq::datasets:read']));
        client.setQueryData(
            ['dq-roster', ''],
            [
                {
                    code: 'tenant_defaults',
                    name: 'Tenant defaults',
                    description: '',
                    level: 'tenant',
                    dataset_count: 4,
                    caller_may_publish: true,
                    members: [],
                },
            ],
        );
        const html = renderToStaticMarkup(
            <QueryClientProvider client={client}>
                <TranslationProvider>
                    <MemoryRouter initialEntries={['/data-quality/publish']}>
                        <Routes>
                            <Route path="/data-quality/publish" element={<PublishStartPage />} />
                        </Routes>
                    </MemoryRouter>
                </TranslationProvider>
            </QueryClientProvider>,
        );

        // The bundle is still readable, so it is still listed and still a link.
        expect(html).toContain('/data-quality/coverage?bundle=tenant_defaults');
        // The run is not: the level admits this tenant, but the caller may not
        // write, and an action nobody may take is not drawn.
        expect(html).not.toContain('/data-quality/publish/tenant_defaults');
    });
});
