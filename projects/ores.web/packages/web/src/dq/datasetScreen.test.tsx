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
import type { BundleRosterBundle } from '@ores/wire-protocol/generated/dq/protocol/bundle_roster_protocol';
import type { DatasetProfileResponse } from '@ores/wire-protocol/generated/dq/protocol/dataset_profile_protocol';
import type { DatasetRowRecord } from '../api/dq.js';
import { TranslationProvider } from '../i18n/Provider.js';
import { SessionProvider } from '../session/SessionProvider.js';
import { DEFAULT_PAGE_SIZE } from '../ui/Pager.js';
import { DatasetPage } from './DatasetPage.js';

/**
 * The dataset page, called the way a person reaches it: a saved address names
 * the dataset, the server answers the dataset's own row and the bundle that
 * carries it, and the page draws the record page the standard shapes: the
 * details, then the provenance, the publications and the contents.
 */

function member(code: string, extra: Record<string, unknown> = {}) {
    return {
        display_order: 1,
        dataset_name: 'ISO 4217 Currency Codes',
        artefact_type: 'currencies',
        artefact_table: 'dq_currencies_artefact_tbl',
        target_subject: 'refdata.v1.ops.publish_currencies_from_dq',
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

/**
 * The dataset's own row, as the profile verb answers it.
 *
 * The descriptions, the methodology and its steps are the seeded ones, so a
 * test asserts what the store holds and not a fixture chosen to match the
 * screen.
 */
function profile(extra: Record<string, unknown> = {}): DatasetProfileResponse {
    return {
        success: true,
        error_message: '',
        record: {
            code: 'iso.currencies',
            name: 'ISO 4217 Currency Codes',
            description:
                'ISO 4217 currency codes, their minor units and the currencies the deployment trades.',
            business_context: 'Every amount, curve and trade names a currency from this set.',
            domain_name: 'Reference Data',
            subject_area_name: 'Currencies',
            catalog_name: 'ISO 4217',
        },
        classification: {
            origin_code: 'Primary',
            nature_code: 'Actual',
            treatment_code: 'Cleaned',
        },
        provenance: {
            source_system: 'ISO',
            license: 'Internal Use Only',
            coding_scheme: 'ISO 4217',
            upstream_dataset_code: '',
            lineage_depth: 0,
            as_of_date: '2026-10-19T00:00:00.000Z',
            ingestion_timestamp: '2026-10-19T09:12:00.000Z',
        },
        audit: {
            version: 2,
            modified_by: 'system',
            recorded_at: '2026-10-19T09:12:00.000Z',
            change_reason_code: 'system.new_record',
            change_commentary: 'Seeded from the ISO list.',
        },
        methodology: {
            id: 'a9b384aa-aa6f-4067-9947-d1ab0e4d798a',
            name: 'ISO List Ingestion',
            version: 1,
            description: 'How the ISO 4217 list is read and its minor units stated.',
            logic_reference:
                'https://github.com/OreStudio/OreStudio/tree/main/projects/ores.seeder/datasets/currencies',
            implementation_details:
                'ISO List Ingestion\n=========================\n\n1. THE LIST\n' +
                '   The published list is read as published.\n' +
                '2. WITHDRAWALS\n' +
                '   A currency the list withdraws is kept while a trade names it.',
        },
        ...extra,
    } as DatasetProfileResponse;
}

const WORLD: readonly BundleRosterBundle[] = [
    {
        code: 'world',
        name: 'World reference data',
        description: '',
        level: 'world',
        dataset_count: 1,
        members: [member('iso.currencies')],
    },
];

/** The label catalogue, with the three classifications mapped as the store maps them. */
const CATALOGUE = {
    labels: [
        {
            code: 'origin_primary',
            label: 'From a primary source',
            description: '',
            backgroundColour: '#3b82f6',
            textColour: '#ffffff',
            severity: 'info',
        },
        {
            code: 'nature_actual',
            label: 'Held as stated',
            description: '',
            backgroundColour: '#22c55e',
            textColour: '#ffffff',
            severity: 'success',
        },
        {
            code: 'treatment_cleaned',
            label: 'Tidied up',
            description: '',
            backgroundColour: '#0ea5e9',
            textColour: '#ffffff',
            severity: 'info',
        },
    ],
    domains: {},
    mapped: {
        dq_origin: { Primary: 'origin_primary' },
        dq_nature: { Actual: 'nature_actual' },
        dq_treatment: { Cleaned: 'treatment_cleaned' },
    },
};

const TABLE = 'dq_currencies_artefact_tbl';

const INSTANCE = '0f5d3d2c-1f6a-4b9e-8a3d-2c1f0e9b8a71';

/**
 * The artefact type's own row.
 *
 * The publish tab states the target tables, and the preview does not carry them:
 * they are the artefact type's, which names one or a family of them as a
 * comma-separated list.
 */
const ARTEFACT_TYPE = {
    code: 'currencies',
    name: 'Currencies',
    description: '',
    artefact_table: TABLE,
    target_table: 'ores_refdata_currencies_tbl,ores_refdata_currency_aliases_tbl',
    target_subject: 'refdata.v1.ops.publish_currencies_from_dq',
    display_order: 1,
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

/**
 * What the preview verb answers, as the store answers it for a seeded dataset.
 *
 * The page reads it for two things the roster does not state: the level the
 * carrying bundle publishes at, and whether that level admits this caller.
 */
function preview(extra: Record<string, unknown> = {}) {
    return {
        success: true,
        error_message: '',
        dataset_code: 'iso.currencies',
        dataset_name: 'ISO 4217 Currency Codes',
        artefact_type: 'currencies',
        artefact_table: 'dq_currencies_artefact_tbl',
        target_subject: 'refdata.v1.ops.publish_currencies_from_dq',
        has_dataset: true,
        has_artefact_type: true,
        staged_count: 160,
        is_publishable: true,
        bundle_code: 'world',
        level: 'world',
        caller_may_publish: false,
        ...extra,
    };
}

function render(
    roster: readonly BundleRosterBundle[],
    path: string,
    code = 'iso.currencies',
    runs: readonly unknown[] = [],
    tables: readonly unknown[] = [],
    page: unknown = null,
    facts: DatasetProfileResponse = profile(),
    previewFacts: Record<string, unknown> = preview(),
): string {
    const client = new QueryClient({ defaultOptions: { queries: { retry: false } } });
    client.setQueryData(['my-access'], access(['dq::datasets:write']));
    client.setQueryData(['dq-profile', code], facts);
    client.setQueryData(['dq-preview', code], previewFacts);
    client.setQueryData(['labels'], CATALOGUE);
    client.setQueryData(['dq-roster', 'dataset', code], roster);
    client.setQueryData(['dq-publications', code], runs);
    client.setQueryData(['dq-artefact-type', 'currencies'], ARTEFACT_TYPE);
    if (tables.length > 0) {
        client.setQueryData(['dq-tables', code], tables);
    }
    if (page !== null) {
        client.setQueryData(['dq-rows', code, TABLE, 0, DEFAULT_PAGE_SIZE], page);
    }
    return renderToStaticMarkup(
        <QueryClientProvider client={client}>
            <TranslationProvider>
                <SessionProvider>
                    <MemoryRouter initialEntries={[path]}>
                        <Routes>
                            <Route path="/data-quality/datasets/:code" element={<DatasetPage />} />
                        </Routes>
                    </MemoryRouter>
                </SessionProvider>
            </TranslationProvider>
        </QueryClientProvider>,
    );
}

describe('the dataset page', () => {
    it('names the dataset, its key and the bundle that carries it', () => {
        const html = render(WORLD, '/data-quality/datasets/iso.currencies');

        expect(html).toContain('ISO 4217 Currency Codes');
        expect(html).toContain('iso.currencies');
        expect(html).toContain('Home');
        expect(html).toContain('Data quality');
        expect(html).toContain('Data library');
        expect(html).toContain('world');
    });

    it("states the dataset's own description, context and commentary", () => {
        const html = render(WORLD, '/data-quality/datasets/iso.currencies');

        expect(html).toContain('Description');
        expect(html).toContain(
            'ISO 4217 currency codes, their minor units and the currencies the deployment trades.',
        );
        expect(html).toContain('Business context');
        expect(html).toContain('Every amount, curve and trade names a currency from this set.');
        expect(html).toContain('Commentary');
        expect(html).toContain('Seeded from the ISO list.');
    });

    it('paints the three classifications from the label catalogue', () => {
        const html = render(WORLD, '/data-quality/datasets/iso.currencies');

        // The catalogue's words, not the codes the row states: a screen never
        // picks the vocabulary a classification is read in.
        expect(html).toContain('From a primary source');
        expect(html).toContain('Held as stated');
        expect(html).toContain('Tidied up');
    });

    it('ends with the last-changed line every record page has', () => {
        const html = render(WORLD, '/data-quality/datasets/iso.currencies');

        expect(html).toContain('Last changed');
        expect(html).toContain('version 2');
        expect(html).toContain('system.new_record');
        expect(html).toContain('Seeded from the ISO list.');
    });

    it('states where the rows are staged, what a publish dispatches to and both counts', () => {
        const html = render(WORLD, '/data-quality/datasets/iso.currencies');

        expect(html).toContain('dq_currencies_artefact_tbl');
        expect(html).toContain('refdata.v1.ops.publish_currencies_from_dq');
        expect(html).toContain('160');
        expect(html).toContain('Ready');
    });

    it('states a published count only where a run is recorded', () => {
        const none = render(WORLD, '/data-quality/datasets/iso.currencies');

        // A dataset no run has written states the words rather than a zero, which
        // would read as a run that wrote nothing.
        expect(none).toContain('Never published');
        expect(none).toContain('Last published');
        expect(none).toContain('Nothing has published this dataset yet.');

        const ran = render(
            [
                {
                    ...WORLD[0]!,
                    members: [
                        member('iso.currencies', {
                            last_run: {
                                has_run: true,
                                published_at: '2026-11-29T21:06:45.838Z',
                                published_by: 'tenant_admin@acme_corporation',
                                outcome: 'published',
                                inserted: 158,
                                updated: 2,
                                skipped: 0,
                                deleted: 0,
                                instance_id: '0f5d3d2c-1f6a-4a4b-9b0e-7a2f5f0f9c11',
                            },
                        }),
                    ],
                },
            ],
            '/data-quality/datasets/iso.currencies',
            'iso.currencies',
        );

        expect(ran).toContain('160');
        expect(ran).toContain('Rows the newest run wrote.');
    });

    it('draws the provenance tab, with the methodology and the steps it states', () => {
        const html = render(WORLD, '/data-quality/datasets/iso.currencies?tab=provenance');

        expect(html).toContain('ISO List Ingestion');
        expect(html).toContain('version 1');
        expect(html).toContain('How the ISO 4217 list is read and its minor units stated.');
        expect(html).toContain('1. THE LIST');
        expect(html).toContain('The published list is read as published.');
        expect(html).toContain('2. WITHDRAWALS');
        expect(html).toContain('A currency the list withdraws is kept while a trade names it.');
        // The methodology is read as the record it is, so its id is stated.
        expect(html).toContain('a9b384aa-aa6f-4067-9947-d1ab0e4d798a');
        expect(html).toContain('Lineage depth');
    });

    it('states that no methodology is assigned', () => {
        const html = render(
            WORLD,
            '/data-quality/datasets/iso.currencies?tab=provenance',
            'iso.currencies',
            [],
            [],
            null,
            profile({
                methodology: {
                    id: '',
                    name: '',
                    version: 0,
                    description: '',
                    logic_reference: '',
                    implementation_details: '',
                },
            }),
        );

        expect(html).toContain('No methodology is assigned.');
    });

    it('draws the publications tab, which says nothing has published yet', () => {
        const html = render(WORLD, '/data-quality/datasets/iso.currencies?tab=publications');

        expect(html).toContain('Nothing has published this dataset yet.');
    });

    it('draws a run the log holds, with its outcome', () => {
        const html = render(
            WORLD,
            '/data-quality/datasets/iso.currencies?tab=publications',
            'iso.currencies',
            [
                {
                    published_at: '2026-11-27T15:49:00.000Z',
                    published_by: 'tenant_admin',
                    mode: 'upsert',
                    target_table: 'dq_currencies_artefact_tbl',
                    records_inserted: 160,
                    records_updated: 0,
                    records_skipped: 2,
                    records_deleted: 0,
                    outcome: 'published_with_warnings',
                    messages: '[{"severity":"warning","text":"2 row(s) were skipped"}]',
                },
            ],
        );

        expect(html).toContain('tenant_admin');
        expect(html).toContain('Published with warnings');
        // A run that warned wears the amber emblem, not a plain word.
        expect(html).toContain('text-warn');
        expect(html).toContain('2 row(s) were skipped');
    });

    it('leads from a run to the run itself, and says so when it names none', () => {
        const instance = '0f5d3d2c-1f6a-4a4b-9b0e-7a2f5f0f9c11';
        const html = render(
            WORLD,
            '/data-quality/datasets/iso.currencies?tab=publications',
            'iso.currencies',
            [
                {
                    dataset_code: 'iso.currencies',
                    instance_id: instance,
                    published_at: '2026-12-01T10:00:07.825Z',
                    published_by: 'tenant_admin',
                    mode: 'upsert',
                    target_table: 'dq_currencies_artefact_tbl',
                    records_inserted: 160,
                    records_updated: 0,
                    records_skipped: 0,
                    records_deleted: 0,
                    outcome: 'published',
                    messages: '[]',
                },
                {
                    dataset_code: 'iso.currencies',
                    instance_id: '',
                    published_at: '2026-11-27T15:49:00.000Z',
                    published_by: 'tenant_admin',
                    mode: 'upsert',
                    target_table: 'dq_currencies_artefact_tbl',
                    records_inserted: 1,
                    records_updated: 0,
                    records_skipped: 0,
                    records_deleted: 0,
                    outcome: 'published',
                    messages: '[]',
                },
            ],
        );

        // The row that names its run opens it; the row from before the log named
        // an instance states why it cannot.
        expect(html).toContain(`/data-quality/publications/${instance}`);
        expect(html).toContain('This run recorded no instance');
        expect(html).toContain('Receipt');
    });

    it('lists the tables the dataset stages into, with their columns and counts', () => {
        const html = render(
            WORLD,
            '/data-quality/datasets/iso.currencies?tab=contents',
            'iso.currencies',
            [],
            [
                {
                    table_name: 'dq_currencies_artefact_tbl',
                    display_order: 1,
                    columns: 'iso_code, numeric_code, name',
                    staged_count: 160,
                },
                {
                    table_name: 'dq_currency_aliases_artefact_tbl',
                    display_order: 2,
                    columns: 'iso_code, alias, locale',
                    staged_count: 12,
                },
            ],
        );

        // The artefact type is the family's name, so the list states it once.
        expect(html).toContain('currencies');
        expect(html).toContain('dq_currencies_artefact_tbl');
        expect(html).toContain('iso_code, numeric_code, name');
        expect(html).toContain('dq_currency_aliases_artefact_tbl');
        expect(html).toContain('12');
    });

    it("draws one table's rows with the columns the rows carry", () => {
        const html = render(
            WORLD,
            `/data-quality/datasets/iso.currencies?tab=contents&table=${TABLE}`,
            'iso.currencies',
            [],
            [
                {
                    table_name: TABLE,
                    display_order: 1,
                    columns: 'iso_code, name',
                    staged_count: 160,
                },
            ],
            {
                columns: [
                    { name: 'iso_code', type: 'text', kind: 'text' },
                    { name: 'name', type: 'text', kind: 'text' },
                ],
                rows: [
                    { iso_code: 'GBP', name: 'Pound Sterling' },
                    { iso_code: 'USD', name: 'US Dollar' },
                ],
                total: 160,
            },
        );

        expect(html).toContain('GBP');
        expect(html).toContain('Pound Sterling');
        expect(html).toContain('Every row staged for iso.currencies is in this table: 160 in all.');
        // Paging is the standard one: the page states its bounds, and the way to
        // the other pages is the shared Pager rather than a button of its own.
        expect(html).toContain('Rows 1–2 of 160');
        expect(html).toContain('Next');
    });

    it('draws an image column as the picture the store holds', () => {
        const html = render(
            WORLD,
            `/data-quality/datasets/iso.countries?tab=contents&table=${TABLE}`,
            'iso.countries',
            [],
            [
                {
                    table_name: TABLE,
                    display_order: 1,
                    columns: 'alpha2_code, image_id',
                    staged_count: 249,
                },
            ],
            {
                columns: [
                    { name: 'alpha2_code', type: 'text', kind: 'text' },
                    { name: 'image_id', type: 'text', kind: 'image' },
                ],
                rows: [{ alpha2_code: 'GB', image_id: 'gb' }],
                total: 249,
            },
        );

        // The cell answers the image's code and the route serves its bytes, so the
        // screen hands the browser a picture instead of printing a reference.
        expect(html).toContain('/api/images/by-code/gb');
        expect(html).toContain('alt="gb"');
        expect(html).not.toContain('>gb<');
    });

    it('draws an image the store holds nothing for as a dash, not a broken picture', () => {
        const html = render(
            WORLD,
            `/data-quality/datasets/iso.countries?tab=contents&table=${TABLE}`,
            'iso.countries',
            [],
            [
                {
                    table_name: TABLE,
                    display_order: 1,
                    columns: 'alpha2_code, image_id',
                    staged_count: 249,
                },
            ],
            {
                columns: [
                    { name: 'alpha2_code', type: 'text', kind: 'text' },
                    { name: 'image_id', type: 'text', kind: 'image' },
                ],
                rows: [{ alpha2_code: 'GB', image_id: null }],
                total: 249,
            },
        );

        expect(html).not.toContain('<img');
        expect(html).toContain('—');
    });

    it('draws the dataset when no bundle carries it, and says no publish acts on it', () => {
        const html = render([], '/data-quality/datasets/iso.currencies');

        // The dataset's own row does not depend on a bundle, so the page draws it
        // and states the gap where the publish facts would be.
        expect(html).toContain('ISO 4217 Currency Codes');
        expect(html).toContain('Reference Data');
        expect(html).toContain('No bundle carries this dataset, so nothing states what a publish');
    });

    it('states the level that refuses the publish, and offers no run', () => {
        const html = render(
            WORLD,
            '/data-quality/datasets/iso.currencies',
            'iso.currencies',
            [],
            [],
            null,
            profile(),
            preview({ caller_may_publish: false }),
        );

        // The preview says the dataset's rows are shared, so the refusal is stated
        // where the publish would be offered, and it names the level rather than a
        // tenant the page never read.
        expect(html).toContain('belongs to a world bundle');
        expect(html).toContain('Only the system tenant may publish it');
        expect(html).not.toContain('You are working in');
        expect(html).not.toContain('/data-quality/publish/');
    });

    it('states a shared dataset that no bundle carries, without claiming a bundle', () => {
        const html = render(
            [],
            '/data-quality/datasets/iso.currencies',
            'iso.currencies',
            [],
            [],
            null,
            profile(),
            preview({ caller_may_publish: false, level: '', bundle_code: '' }),
        );

        expect(html).toContain('and no bundle carries it');
        expect(html).not.toContain('belongs to a world bundle');
        expect(html).not.toContain('/data-quality/publish/');
    });

    it('offers the run to a caller the level admits', () => {
        const html = render(
            WORLD,
            '/data-quality/datasets/iso.currencies',
            'iso.currencies',
            [],
            [],
            null,
            profile(),
            preview({ caller_may_publish: true }),
        );

        expect(html).toContain('/data-quality/publish/');
        expect(html).not.toContain('Only the system tenant may publish it');
    });
});

/** The same dataset in a tenant bundle, whose level decides the caller's tenant. */
const TENANT: readonly BundleRosterBundle[] = [
    {
        code: 'acme_corporation',
        name: 'Acme Corporation',
        description: '',
        level: 'tenant',
        dataset_count: 1,
        members: [member('iso.currencies')],
    },
];

/**
 * The same dataset in a tenant bundle and a world one.
 *
 * The roster attaches its members to one carrier, which is the lowest bundle
 * code, while the preview answers the most restrictive of their levels. The
 * carrier the page reads first is therefore not always the bundle the level
 * came from.
 */
const CROSSED: readonly BundleRosterBundle[] = [
    {
        code: 'acme_corporation',
        name: 'Acme Corporation',
        description: '',
        level: 'tenant',
        dataset_count: 1,
        members: [member('iso.currencies')],
    },
    {
        code: 'world',
        name: 'World reference data',
        description: '',
        level: 'world',
        dataset_count: 1,
        members: [],
    },
];

describe('the dataset publish tab', () => {
    it('states the destination of a world dataset and the bundle its level comes from', () => {
        const html = render(WORLD, '/data-quality/datasets/iso.currencies?tab=publish');

        // The tab is the page's own, and its first step states the destination
        // rather than offering it: the staging table, the tables the artefact
        // type names, the subject, and the tenant the level decides.
        expect(html).toContain('Publish</button>');
        expect(html).toContain('Artefact table');
        expect(html).toContain(TABLE);
        expect(html).toContain('Target tables');
        expect(html).toContain('ores_refdata_currencies_tbl');
        expect(html).toContain('ores_refdata_currency_aliases_tbl');
        expect(html).toContain('refdata.v1.ops.publish_currencies_from_dq');
        expect(html).toContain('world level, from bundle World reference data (world)');
        expect(html).toContain('The system tenant');
        expect(html).not.toContain('The tenant you are working in');
    });

    it('states the destination of a tenant dataset as the tenant that asked', () => {
        const html = render(
            TENANT,
            '/data-quality/datasets/iso.currencies?tab=publish',
            'iso.currencies',
            [],
            [],
            null,
            profile(),
            preview({
                level: 'tenant',
                bundle_code: 'acme_corporation',
                caller_may_publish: true,
            }),
        );

        // The level is the bundle's, so the page names the bundle it came from
        // and the tenant that level decides, which is the caller's own.
        expect(html).toContain('tenant level, from bundle Acme Corporation (acme_corporation)');
        expect(html).toContain('The tenant you are working in');
        expect(html).not.toContain('The system tenant');
    });

    it('names the bundle that states the level, not the carrier it read first', () => {
        const html = render(
            CROSSED,
            '/data-quality/datasets/iso.currencies?tab=publish',
            'iso.currencies',
            [],
            [],
            null,
            profile(),
            preview({
                level: 'world',
                bundle_code: 'world',
                caller_may_publish: true,
            }),
        );

        // The level is the most restrictive of the bundles that carry the
        // dataset, and the preview names a bundle that states it, so the page
        // names that bundle rather than the tenant bundle the roster attached its
        // members to.
        expect(html).toContain('world level, from bundle World reference data (world)');
        expect(html).not.toContain('from bundle Acme Corporation');

        // The header states the level the preview answered too, so the page does
        // not say tenant above a tab that says world.
        expect(html).toContain('iso.currencies · world');
        expect(html).not.toContain('iso.currencies · tenant');
    });

    it('refuses a dataset no bundle carries, and offers no run', () => {
        const html = render(
            [],
            '/data-quality/datasets/iso.currencies?tab=publish',
            'iso.currencies',
            [],
            [],
            null,
            profile(),
            preview({ bundle_code: '', level: '', caller_may_publish: true }),
        );

        // With no bundle there is no level, and with no level nothing states
        // where a run writes, so the screen states the gap and offers no run.
        expect(html).toContain('Undecided: no bundle carries this dataset');
        expect(html).toContain(
            'No bundle carries this dataset, so nothing states which tenant receives the rows.',
        );
        expect(html).not.toContain('Insert only');
        expect(html).not.toContain('/data-quality/publish/');
    });

    it('refuses a dataset with no staged rows before the run', () => {
        const html = render(
            WORLD,
            '/data-quality/datasets/iso.currencies?tab=publish',
            'iso.currencies',
            [],
            [],
            null,
            profile(),
            preview({ staged_count: 0, caller_may_publish: true }),
        );

        expect(html).toContain(
            'This dataset has no staged rows, so a publish would write nothing. No run is offered.',
        );
        expect(html).not.toContain('Insert only');
    });

    it('draws the refusal of a caller the level does not admit, and offers no run', () => {
        const html = render(
            WORLD,
            '/data-quality/datasets/iso.currencies?tab=publish',
            'iso.currencies',
            [],
            [],
            null,
            profile(),
            preview({ caller_may_publish: false }),
        );

        expect(html).toContain('This dataset belongs to a world bundle');
        expect(html).toContain('Only the system tenant may publish it');
        expect(html).not.toContain('Insert only');
    });

    it('offers the three modes as the only choice the screen makes', () => {
        const html = render(
            WORLD,
            '/data-quality/datasets/iso.currencies?tab=publish&step=mode',
            'iso.currencies',
            [],
            [],
            null,
            profile(),
            preview({ caller_may_publish: true }),
        );

        expect(html).toContain('Upsert');
        expect(html).toContain('Insert only');
        expect(html).toContain('Replace all');
        expect(html).toContain('How the run writes');
        expect((html.match(/aria-checked="true"/g) ?? []).length).toBe(1);
    });

    it('draws a run that changed nothing as a success, with the skipped count', () => {
        const html = render(
            WORLD,
            '/data-quality/datasets/iso.currencies?tab=publish&step=receipt',
            'iso.currencies',
            [
                {
                    dataset_code: 'iso.currencies',
                    instance_id: INSTANCE,
                    published_at: '2026-12-01T10:00:07.825Z',
                    published_by: 'tenant_admin',
                    mode: 'upsert',
                    target_table: 'ores_refdata_currencies_tbl',
                    records_inserted: 0,
                    records_updated: 0,
                    records_skipped: 160,
                    records_deleted: 0,
                    outcome: 'published',
                    messages: '[]',
                },
            ],
            [],
            null,
            profile(),
            preview({ caller_may_publish: true }),
        );

        // A run that wrote nothing is the catalogue agreeing, not a failure: the
        // skipped count is what says so, and the screen states it as a success.
        expect(html).toContain('Nothing changed: all 160 rows were skipped');
        expect(html).toContain('border-up');
        expect(html).toContain('Published');
        expect(html).not.toContain('Failed');
    });

    it('states a correction as one row written and the rest skipped', () => {
        const html = render(
            WORLD,
            '/data-quality/datasets/iso.currencies?tab=publish&step=receipt',
            'iso.currencies',
            [
                {
                    dataset_code: 'iso.currencies',
                    instance_id: INSTANCE,
                    published_at: '2026-12-01T10:00:07.825Z',
                    published_by: 'tenant_admin',
                    mode: 'upsert',
                    target_table: 'ores_refdata_currencies_tbl',
                    records_inserted: 0,
                    records_updated: 1,
                    records_skipped: 159,
                    records_deleted: 0,
                    outcome: 'published',
                    messages: '[]',
                },
            ],
            [],
            null,
            profile(),
            preview({ caller_may_publish: true }),
        );

        // The skipped count is the evidence that the correction disturbed nothing
        // else, so the receipt states the one row it wrote and the rest it left
        // alone, in that order.
        expect(html).toContain(
            'The correction carried: 1 row updated and 159 skipped, so the rest of the ' +
                'catalogue did not move.',
        );
        // A run that changed one row is not the run that changed nothing.
        expect(html).not.toContain('Nothing changed: all');
    });

    it("draws the receipt's counts, outcome, messages and who ran it", () => {
        const html = render(
            WORLD,
            '/data-quality/datasets/iso.currencies?tab=publish&step=receipt',
            'iso.currencies',
            [
                {
                    dataset_code: 'iso.currencies',
                    instance_id: INSTANCE,
                    published_at: '2026-12-01T10:00:07.825Z',
                    published_by: 'tenant_admin',
                    mode: 'upsert',
                    target_table: 'ores_refdata_currencies_tbl',
                    records_inserted: 155,
                    records_updated: 5,
                    records_skipped: 0,
                    records_deleted: 1,
                    outcome: 'published',
                    messages: '[{"severity":"info","text":"The catalogue was rewritten."}]',
                },
            ],
            [],
            null,
            profile(),
            preview({ caller_may_publish: true }),
        );

        expect(html).toContain('Inserted');
        expect(html).toContain('Updated');
        expect(html).toContain('Skipped');
        expect(html).toContain('Deleted');
        expect(html).toContain('>155</td>');
        expect(html).toContain('>5</td>');
        expect(html).toContain('>1</td>');
        expect(html).toContain('The catalogue was rewritten.');
        expect(html).toContain('Run by tenant_admin, at 2026-12-01T10:00:07.825Z.');
        expect(html).toContain(`/data-quality/publications/${INSTANCE}`);
        expect(html).not.toContain('Nothing changed');
    });
});

/** The identity the contents read hands out with each row. */
const ROW_ID = '5f2c8f0e-0000-0000-0000-0000000000c1';

/** The same table, with one row open as a record. */
const ROW_PATH = `/data-quality/datasets/iso.currencies?tab=contents&table=${TABLE}&row=${ROW_ID}`;

/**
 * The reason vocabulary a correction reads.
 *
 * The screen offers the reason the change allows: until a field changes it states
 * the non-material one, which is why that code is here beside the correction.
 */
const AMEND_REASONS = [
    {
        code: 'common.non_material_update',
        description: 'No material change',
        requiresCommentary: false,
    },
    { code: 'common.correction', description: 'Correction', requiresCommentary: true },
];

/** One staged row, as the record read answers it. */
function rowRecord(overrides: Record<string, unknown> = {}): DatasetRowRecord {
    return {
        columns: [
            { name: 'iso_code', type: 'text', kind: 'text' },
            { name: 'name', type: 'text', kind: 'text' },
        ],
        row: {
            row_id: ROW_ID,
            iso_code: 'GBP',
            name: 'Pound Sterling',
            version: 3,
            modified_by: 'priya',
            recorded_at: '2026-12-01T09:00:00Z',
            change_reason_code: 'common.correction',
            ...overrides,
        },
    };
}

/** The row editor, over the record and the reasons the screen reads. */
function renderEditor(
    record: DatasetRowRecord = rowRecord(),
    reasons: readonly unknown[] = AMEND_REASONS,
): string {
    const client = new QueryClient({ defaultOptions: { queries: { retry: false } } });
    client.setQueryData(['my-access'], access(['dq::datasets:write']));
    client.setQueryData(['dq-profile', 'iso.currencies'], profile());
    client.setQueryData(['dq-preview', 'iso.currencies'], preview());
    client.setQueryData(['labels'], CATALOGUE);
    client.setQueryData(['dq-roster', 'dataset', 'iso.currencies'], WORLD);
    client.setQueryData(['dq-publications', 'iso.currencies'], []);
    client.setQueryData(
        ['dq-tables', 'iso.currencies'],
        [{ table_name: TABLE, display_order: 1, columns: 'iso_code, name', staged_count: 160 }],
    );
    client.setQueryData(['dq-row', 'iso.currencies', TABLE, ROW_ID], record);
    client.setQueryData(['reference-data-reasons', 'amend'], reasons);
    return renderToStaticMarkup(
        <QueryClientProvider client={client}>
            <TranslationProvider>
                <SessionProvider>
                    <MemoryRouter initialEntries={[ROW_PATH]}>
                        <Routes>
                            <Route path="/data-quality/datasets/:code" element={<DatasetPage />} />
                        </Routes>
                    </MemoryRouter>
                </SessionProvider>
            </TranslationProvider>
        </QueryClientProvider>,
    );
}

describe('the staged row editor', () => {
    it('states both acts and the hazard before either is taken', () => {
        const html = renderEditor();

        // The screen exists to keep the two acts apart, so both are stated and the
        // save never implies that the target changed.
        expect(html).toContain(
            'Two acts, kept apart: this save changes the staged row, and the dataset is published ' +
                'separately before the target tables change.',
        );
        expect(html).toContain('Changes the staged row only.');

        // The hazard the identity decision names is stated before the save.
        expect(html).toContain(
            'The next seed rewrites this table from its source, so a hand correction is reverted ' +
                'unless the source file changes too.',
        );

        // The row is named by the identity the store gave it, and its provenance is
        // what a page read drops: the version and the reason it last states.
        expect(html).toContain(ROW_ID);
        expect(html).toContain('Last changed by');
        expect(html).toContain('priya');
        expect(html).toContain('common.correction');
    });

    it('draws the row a person reads before they change it', () => {
        const html = renderEditor();

        // The values are the record's own, in the columns the store states.
        expect(html).toContain('iso_code');
        expect(html).toContain('GBP');
        expect(html).toContain('Pound Sterling');
    });

    it('states a seeded row as one no correction has touched', () => {
        // A row straight from the pipeline carries no correction, so the record
        // says so in a word rather than leaving three fields blank.
        const html = renderEditor(
            rowRecord({ modified_by: '', recorded_at: '', change_reason_code: '' }),
        );

        expect(html.match(/Never/g)?.length).toBe(3);
    });

    it('offers the reason the change allows, from the vocabulary the store holds', () => {
        // Nothing has changed yet, so the reason the save may carry is the
        // non-material one: a record that states a change it did not make would be
        // accepted by the store and lie about itself.
        const html = renderEditor();

        expect(html).toContain('No material change');
        // The reason and the commentary are the two facts the record standard
        // requires of a save, so both are drawn beside the fields they change.
        expect(html).toContain('Commentary');
    });

    it('offers the correction on a row the read named, and not on one it left anonymous', () => {
        const named = render(
            WORLD,
            `/data-quality/datasets/iso.currencies?tab=contents&table=${TABLE}`,
            'iso.currencies',
            [],
            [{ table_name: TABLE, display_order: 1, columns: 'iso_code, name', staged_count: 2 }],
            {
                columns: [
                    { name: 'iso_code', type: 'text', kind: 'text' },
                    { name: 'name', type: 'text', kind: 'text' },
                ],
                rows: [{ row_id: ROW_ID, iso_code: 'GBP', name: 'Pound Sterling' }],
                total: 1,
            },
        );
        expect(named).toContain('Correct this row');

        // A row the read did not name cannot be corrected: there is no identity to
        // address, and a correction without one would write a row position.
        const anonymous = render(
            WORLD,
            `/data-quality/datasets/iso.currencies?tab=contents&table=${TABLE}`,
            'iso.currencies',
            [],
            [{ table_name: TABLE, display_order: 1, columns: 'iso_code, name', staged_count: 1 }],
            {
                columns: [{ name: 'iso_code', type: 'text', kind: 'text' }],
                rows: [{ iso_code: 'GBP' }],
                total: 1,
            },
        );
        expect(anonymous).not.toContain('Correct this row');
    });
});
