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
import type { AccountAccess } from '@ores/wire-protocol/browser';
import type { BundleRosterBundle } from '@ores/wire-protocol/generated/dq/protocol/bundle_roster_protocol';
import { TranslationProvider } from '../i18n/Provider.js';
import { CoveragePage } from './CoveragePage.js';

/**
 * The coverage list, called the way a person reaches it: the roster in the query
 * cache, drawn as the bundles of each level beside the datasets of the bundle in
 * view, each dataset with what it has staged and the reason it cannot publish.
 */

function member(code: string, extra: Record<string, unknown> = {}) {
    return {
        display_order: 1,
        dataset_name: `${code} dataset`,
        artefact_type: 'currency',
        artefact_table: 'dq_currencies_artefact_tbl',
        target_subject: 'refdata_currencies',
        has_dataset: true,
        has_artefact_type: true,
        staged_count: 160,
        is_publishable: true,
        optional: false,
        dataset_code: code,
        last_run: {
            has_run: false,
            published_at: '',
            published_by: '',
            outcome: '',
            inserted: 0,
            updated: 0,
            skipped: 0,
            deleted: 0,
            instance_id: '',
        },
        ...extra,
    };
}

const WORLD: readonly BundleRosterBundle[] = [
    {
        code: 'world',
        name: 'World reference data',
        description: '',
        level: 'world',
        dataset_count: 3,
        members: [
            member('currencies'),
            member('calendars', { has_dataset: false }),
            member('lei_entities', { staged_count: 0, is_publishable: false }),
        ],
    },
];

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

function render(roster: readonly BundleRosterBundle[], mayPublish = true): string {
    const client = new QueryClient({ defaultOptions: { queries: { retry: false } } });
    client.setQueryData(['dq-roster', ''], roster);
    client.setQueryData(['dq-roster', roster[0]?.code ?? ''], roster);
    client.setQueryData(
        ['my-access'],
        access(mayPublish ? ['dq::datasets:write'] : ['dq::datasets:read']),
    );
    return renderToStaticMarkup(
        <QueryClientProvider client={client}>
            <TranslationProvider>
                <MemoryRouter initialEntries={['/data-quality/coverage']}>
                    <CoveragePage />
                </MemoryRouter>
            </TranslationProvider>
        </QueryClientProvider>,
    );
}

describe('the coverage screen', () => {
    it('draws the bundles of each level beside the table of one bundle', () => {
        const html = render(WORLD);

        expect(html).toContain('Data library');
        expect(html).toContain('world');
        expect(html).toContain('World reference data');
        expect(html).toContain('data-quality');
        expect(html).toContain('world · 3 datasets · world level');
    });

    it('draws each dataset with what it staged and why it cannot publish', () => {
        const html = render(WORLD);

        expect(html).toContain('currencies');
        expect(html).toContain('160');
        expect(html).toContain('Metadata complete');
        expect(html).toContain('No dataset row');
        expect(html).toContain('No staged rows');
    });

    it('draws the rows the newest run wrote, and a dash for a member it never ran', () => {
        const html = render([
            {
                ...WORLD[0]!,
                members: [
                    member('currencies', {
                        last_run: {
                            has_run: true,
                            published_at: '2026-11-29T21:06:45.838Z',
                            published_by: 'tenant_admin@acme_corporation',
                            outcome: 'published',
                            inserted: 155,
                            updated: 5,
                            skipped: 0,
                            deleted: 0,
                            instance_id: '0f5d3d2c-1f6a-4a4b-9b0e-7a2f5f0f9c11',
                        },
                    }),
                ],
            },
        ]);

        // The count is what landed, so inserted and updated together, and the run's
        // outcome is named beside it: a number alone would not say whether the run
        // finished or warned.
        expect(html).toContain('160');
        expect(html).toContain('Published');
        expect(html).not.toContain('160160');
    });

    it('filter by state and by words, so a person reads the rows that need work', () => {
        const html = render(WORLD);

        expect(html).toContain('Filter by dataset or artefact type');
        expect(html).toContain('Every state');
        expect(html).toContain('Not ready');
        // The state that would need what the target holds is not offered, because
        // the read answers the last run and not a holding: an option that matched
        // everything would lie.
        expect(html).not.toContain('Not fully published');
    });

    it('says where the rows of each level live', () => {
        const html = render(WORLD);

        expect(html).toContain('One copy, in the system tenant, read where it lies.');
    });

    it('draws a fresh database as a sentence and not as a failure', () => {
        const html = render([]);

        expect(html).toContain('This database holds no bundle yet');
        expect(html).not.toContain('Staged');
    });
});

describe("the coverage screen's publish action", () => {
    it('is offered to a caller who may publish', () => {
        const html = render(WORLD);
        expect(html).toContain('>Publish</button>');
    });

    it('is not drawn for a caller who may only read', () => {
        const html = render(WORLD, false);
        expect(html).not.toContain('>Publish</button>');
    });
});
