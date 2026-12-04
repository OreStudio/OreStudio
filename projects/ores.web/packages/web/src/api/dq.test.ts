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

import { afterEach, describe, expect, it, vi } from 'vitest';
import type { BundleRosterMember } from '@ores/wire-protocol/generated/dq/protocol/bundle_roster_protocol';
import {
    imageSrc,
    publishDataset,
    readBundleRoster,
    readDatasetProfile,
    readDatasetRows,
    reasonOf,
} from './dq.js';

/**
 * The DQ read, and the readiness the coverage screen draws from it.
 *
 * The roster's envelope is asserted here because a screen that read the wrong
 * key would draw an empty page and look like a tenant with no reference data,
 * which is the failure the coverage screen exists to catch.
 */

afterEach(() => {
    vi.unstubAllGlobals();
});

describe('the bundle roster read', () => {
    it('takes the bundles from the answer the server writes', async () => {
        vi.stubGlobal(
            'fetch',
            async () =>
                new Response(
                    JSON.stringify({
                        success: true,
                        error_message: '',
                        bundles: [
                            {
                                code: 'party_essentials',
                                name: 'Party essentials',
                                level: 'tenant',
                                dataset_count: 2,
                                members: [],
                            },
                        ],
                    }),
                    { status: 200 },
                ),
        );

        const bundles = await readBundleRoster();

        expect(bundles.map((one) => one.code)).toEqual(['party_essentials']);
        expect(bundles[0].level).toBe('tenant');
    });

    it('asks for the members of the bundle it names', async () => {
        const asked: string[] = [];
        vi.stubGlobal('fetch', async (url: string) => {
            asked.push(url);
            return new Response(JSON.stringify({ success: true, error_message: '', bundles: [] }), {
                status: 200,
            });
        });

        await readBundleRoster('world');

        expect(asked[0]).toContain('bundle_code=world');
    });

    it('reports what the server said when the read fails', async () => {
        vi.stubGlobal(
            'fetch',
            async () =>
                new Response(
                    JSON.stringify({
                        success: false,
                        error_message: 'The store is not reachable.',
                        bundles: [],
                    }),
                    { status: 200 },
                ),
        );

        await expect(readBundleRoster()).rejects.toThrow('The store is not reachable.');
    });
});

describe('why a bundle member is not ready', () => {
    const member: BundleRosterMember = {
        display_order: 1,
        dataset_code: 'refdata.conventions',
        dataset_name: 'Conventions',
        artefact_type: 'conventions',
        artefact_table: 'dq_conventions_artefact_tbl',
        target_subject: 'refdata.v1.ops.publish',
        has_dataset: true,
        has_artefact_type: true,
        staged_count: 12,
        is_publishable: true,
        optional: false,
    };

    it('names the missing dataset', () => {
        expect(reasonOf({ ...member, has_dataset: false })).toBe('no dataset');
    });

    it('names the missing artefact type', () => {
        expect(reasonOf({ ...member, has_artefact_type: false })).toBe('no artefact type');
    });

    it('names the missing target subject', () => {
        expect(reasonOf({ ...member, target_subject: '' })).toBe('no target subject');
    });

    it('names the member whose table staged no rows', () => {
        expect(reasonOf({ ...member, staged_count: 0 })).toBe('no staged rows');
    });

    it('is ready when the dataset, its type, its subject and its rows are there', () => {
        expect(reasonOf(member)).toBeNull();
    });
});

/**
 * The profile read, driven the way the page drives it: through the parser.
 *
 * The page's own suite seeds the answer it draws, so it never sees the boundary.
 * This one does, which is what caught the read dropping the groups the server
 * sent: a schema that names fewer keys than the server writes returns the object
 * without them, and the page then reads through a group that is not there.
 */
describe('the dataset profile read', () => {
    const answer = {
        success: true,
        error_message: '',
        record: {
            code: 'refdata.conventions',
            name: 'Conventions',
            description: 'The curated index and instrument convention set.',
            business_context: 'The conventions trade builders resolve an index by.',
            domain_name: 'Reference Data',
            subject_area_name: 'Trading',
            catalog_name: 'ORE Analytics',
        },
        classification: {
            origin_code: 'Primary',
            nature_code: 'Actual',
            treatment_code: 'Raw',
        },
        provenance: {
            source_system: 'ORESTUDIO',
            license: 'Internal Use Only',
            coding_scheme: 'NONE',
            upstream_dataset_code: '',
            lineage_depth: 0,
            as_of_date: '2026-11-28 00:00:00.000Z',
            ingestion_timestamp: '2026-11-28 21:06:45.838Z',
        },
        audit: {
            version: 1,
            modified_by: 'system',
            recorded_at: '2026-11-28 21:06:45.838Z',
            change_reason_code: 'system.new_record',
            change_commentary: 'System seed data',
        },
        methodology: {
            id: 'ea8dcc3c-f5f1-4d04-a07e-06df008d0b5d',
            name: 'Convention Curation Methodology',
            version: 1,
            description: 'How the convention set is curated.',
            logic_reference: 'https://github.com/OreStudio/OreStudio',
            implementation_details: '1. SOURCE OF TRUTH\n   conventions.tsv is the dataset.',
        },
    };

    it('keeps every group the server answers', async () => {
        vi.stubGlobal('fetch', async () => new Response(JSON.stringify(answer), { status: 200 }));

        const profile = await readDatasetProfile('refdata.conventions');

        expect(profile.record.code).toBe('refdata.conventions');
        expect(profile.classification.nature_code).toBe('Actual');
        expect(profile.provenance.source_system).toBe('ORESTUDIO');
        expect(profile.audit.change_reason_code).toBe('system.new_record');
        expect(profile.methodology.name).toBe('Convention Curation Methodology');
    });

    it('refuses an answer that dropped a group, rather than answering through it', async () => {
        const { audit: _dropped, ...withoutAudit } = answer;
        vi.stubGlobal(
            'fetch',
            async () =>
                new Response(JSON.stringify({ ...withoutAudit, success: false }), { status: 200 }),
        );

        await expect(readDatasetProfile('refdata.conventions')).rejects.toThrow(/audit/);
    });

    it('reports what the server said when the read fails', async () => {
        vi.stubGlobal(
            'fetch',
            async () =>
                new Response(
                    JSON.stringify({
                        ...answer,
                        success: false,
                        error_message: 'No dataset called no.such.dataset is readable here',
                    }),
                    { status: 200 },
                ),
        );

        await expect(readDatasetProfile('no.such.dataset')).rejects.toThrow(
            'No dataset called no.such.dataset is readable here',
        );
    });
});

/**
 * The rows read, driven through the parser like the profile read.
 *
 * A column states its kind so the screen knows to draw a picture. A page whose
 * kind was dropped would print the image's code and look like a column of words,
 * so the read refuses an answer that disagrees with it rather than drawing one.
 */
describe('the dataset rows read', () => {
    const page = (columns: readonly unknown[]): string =>
        JSON.stringify({ columns, rows: [{ alpha2_code: 'GB', image_id: 'gb' }], total: 1 });

    const answer = (rows: string) =>
        JSON.stringify({ success: true, error_message: '', tables: [], rows });

    it('keeps the kind a column states', async () => {
        vi.stubGlobal(
            'fetch',
            async () =>
                new Response(
                    answer(
                        page([
                            { name: 'alpha2_code', type: 'text', kind: 'text' },
                            { name: 'image_id', type: 'text', kind: 'image' },
                        ]),
                    ),
                    { status: 200 },
                ),
        );

        const rows = await readDatasetRows('iso.countries', 'ores_dq_countries_artefact_tbl');

        expect(rows.columns.map((column) => column.kind)).toStrictEqual(['text', 'image']);
    });

    it('refuses a column that states no kind', async () => {
        vi.stubGlobal(
            'fetch',
            async () =>
                new Response(answer(page([{ name: 'alpha2_code', type: 'text' }])), {
                    status: 200,
                }),
        );

        await expect(
            readDatasetRows('iso.countries', 'ores_dq_countries_artefact_tbl'),
        ).rejects.toThrow();
    });

    it('points an image at the route that serves its bytes', () => {
        expect(imageSrc('gb').endsWith('/api/images/by-code/gb')).toBe(true);
        expect(imageSrc('a b').endsWith('/api/images/by-code/a%20b')).toBe(true);
    });
});

describe('publishing one dataset', () => {
    it('posts the dataset, the mode and the person, and answers the run', async () => {
        const asked: { url: string; init: RequestInit }[] = [];
        vi.stubGlobal('fetch', async (url: string, init: RequestInit) => {
            asked.push({ url, init });
            return new Response(
                JSON.stringify({
                    success: true,
                    message: '',
                    instance_id: '7f3c-4a91-9d20',
                    datasets_dispatched: 1,
                }),
                { status: 200 },
            );
        });

        const answer = await publishDataset({
            datasetCode: 'iso.currencies',
            mode: 'insert_only',
            publishedBy: 'priya',
            resolveDependencies: false,
        });

        expect(asked[0]?.url).toContain('/api/v1/dq/publish_datasets');
        expect(JSON.parse(String(asked[0]?.init.body))).toStrictEqual({
            dataset_code: 'iso.currencies',
            mode: 'insert_only',
            published_by: 'priya',
            resolve_dependencies: false,
        });
        expect(answer.success).toBe(true);
        expect(answer.instance_id).toBe('7f3c-4a91-9d20');
    });

    it('answers a refusal in the service’s own words rather than throwing', async () => {
        vi.stubGlobal(
            'fetch',
            async () =>
                new Response(
                    JSON.stringify({
                        success: false,
                        message: 'The level of bundle world does not admit this tenant.',
                        instance_id: '',
                        datasets_dispatched: 0,
                    }),
                    { status: 200 },
                ),
        );

        const answer = await publishDataset({
            datasetCode: 'iso.currencies',
            mode: 'upsert',
            publishedBy: 'priya',
            resolveDependencies: false,
        });

        expect(answer.success).toBe(false);
        expect(answer.message).toBe('The level of bundle world does not admit this tenant.');
    });
});
