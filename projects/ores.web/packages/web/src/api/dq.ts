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

import { z } from 'zod';
import type {
    BundleRosterBundle,
    BundleRosterResponse,
} from '@ores/wire-protocol/generated/dq/protocol/bundle_roster_protocol';
import type { DatasetPublication } from '@ores/wire-protocol/generated/dq/protocol/dataset_publications_protocol';
import type {
    BundlePublishPlanEntry,
    BundlePublishPlanResponse,
} from '@ores/wire-protocol/generated/dq/protocol/bundle_publish_plan_protocol';
import type { PublishBundleResponse } from '@ores/wire-protocol/generated/dq/protocol/publish_bundle_protocol';
import type { PublishDatasetsResponse } from '@ores/wire-protocol/generated/dq/protocol/publish_datasets_protocol';
import type { ArtefactType } from '@ores/wire-protocol/generated/dq/domain/artefact_type';
import type { PublicationRunsResponse } from '@ores/wire-protocol/generated/dq/protocol/publication_runs_protocol';
import { workflowProgressSchema, type WorkflowProgress } from '@ores/wire-protocol/browser';
import type { DatasetProfileResponse } from '@ores/wire-protocol/generated/dq/protocol/dataset_profile_protocol';
import type { DatasetPreviewResponse } from '@ores/wire-protocol/generated/dq/protocol/dataset_preview_protocol';
import type { DatasetTable } from '@ores/wire-protocol/generated/dq/protocol/dataset_contents_protocol';
import { baseFor } from './servers.js';
import { request } from './transport.js';

/**
 * The DQ screens' reads.
 *
 * The roster is the one read the coverage screen needs. It answers the level
 * each bundle publishes at, how many datasets it carries and, for the bundle a
 * caller names, its members with the number of rows each has staged. The
 * bundles and the members are not read as separate collections: the roster
 * resolves both against the store's own discovery functions, which is where the
 * staged count comes from and what lets a tenant read a shared bundle.
 *
 * The screen names the module in VITE_ORE_CPP_SCREENS, so a build can send this
 * call to the C++ server while the rest of the application stays where it is.
 */

const CPP = baseFor('dq');

const JSON_HEADERS = { 'Content-Type': 'application/json' } as const;

/**
 * The bundle roster, or the roster with one bundle's members.
 *
 * The server takes the staged count with one count per member, so it is asked
 * for the bundle in view and never for the roster as a whole. A dataset's own
 * page knows the dataset and not the bundle that carries it, so it names the
 * dataset and the server resolves the bundle.
 */
export async function readBundleRoster(
    bundleCode = '',
    datasetCode = '',
): Promise<readonly BundleRosterBundle[]> {
    const params = new URLSearchParams();
    if (bundleCode !== '') {
        params.set('bundle_code', bundleCode);
    }
    if (datasetCode !== '') {
        params.set('dataset_code', datasetCode);
    }
    const query = params.size === 0 ? '' : `?${params.toString()}`;
    const page = await request(`${CPP}/api/v1/dq/bundle_roster${query}`, { method: 'GET' });
    const answer = z
        .object({
            success: z.boolean(),
            error_message: z.string(),
            bundles: z.array(z.looseObject({})),
        })
        .parse(page) as unknown as BundleRosterResponse;
    if (!answer.success) {
        throw new Error(answer.error_message);
    }
    return answer.bundles;
}

/**
 * The runs that published one dataset, newest first.
 *
 * The log states an outcome and the messages the run produced, so a screen can
 * say whether a publication worked and why it did not, and not only when it last
 * happened.
 */
export async function readDatasetPublications(
    datasetCode: string,
): Promise<readonly DatasetPublication[]> {
    const page = await request(
        `${CPP}/api/v1/dq/dataset_publications?dataset_code=${encodeURIComponent(datasetCode)}`,
        { method: 'GET' },
    );
    const answer = z
        .object({
            success: z.boolean(),
            error_message: z.string(),
            publications: z.array(z.looseObject({})),
        })
        .parse(page) as unknown as {
        success: boolean;
        error_message: string;
        publications: readonly DatasetPublication[];
    };
    if (!answer.success) {
        throw new Error(answer.error_message);
    }
    return answer.publications;
}

/**
 * Why a bundle member cannot publish, when it cannot.
 *
 * The four reasons have different owners, which is why the screen states one and
 * not "not ready": a member with no dataset row, no artefact type, or no target
 * subject is DQ's to fix, and a member whose staging table holds no rows is the
 * importer's. The server states the three facts the first three reasons rest on,
 * so the screen reads them and never a sentence the server wrote about a
 * missing row.
 */
export type NotReadyReason =
    'no dataset' | 'no artefact type' | 'no target subject' | 'no staged rows';

/**
 * The facts a reason rests on.
 *
 * Both the roster's members and the plan's entries state these four, so the one
 * definition of ready answers whichever read a screen holds, and neither screen
 * states a reason the server did not state the facts for.
 */
export interface ReadinessFacts {
    readonly has_dataset: boolean;
    readonly has_artefact_type: boolean;
    readonly target_subject: string;
    readonly staged_count: number;
}

/** The reason one dataset is not ready, or null when it is. */
export function reasonOf(member: ReadinessFacts): NotReadyReason | null {
    if (!member.has_dataset) {
        return 'no dataset';
    }
    if (!member.has_artefact_type) {
        return 'no artefact type';
    }
    if (member.target_subject === '') {
        return 'no target subject';
    }
    if (member.staged_count === 0) {
        return 'no staged rows';
    }
    return null;
}

/**
 * What publishing one bundle would dispatch, in the order it would dispatch it.
 *
 * The plan is the run itself and not the bundle's member list: the delta between
 * the two is the dependency closure, which only the server resolves. A dataset the
 * run leaves out is in this answer with `in_run` false, because a run smaller than
 * the person expected has to say what was not in it.
 */
export async function readBundlePublishPlan(
    bundleCode: string,
    optedIn: readonly string[] = [],
): Promise<BundlePublishPlanResponse> {
    const params = new URLSearchParams({ bundle_code: bundleCode });
    if (optedIn.length > 0) {
        params.set('opted_in', optedIn.join(','));
    }
    const answer = z
        .object({
            success: z.boolean(),
            error_message: z.string(),
            level: z.string(),
            entries: z.array(z.looseObject({})),
        })
        .parse(
            await request(`${CPP}/api/v1/dq/bundle_publish_plan?${params.toString()}`, {
                method: 'GET',
            }),
        ) as unknown as BundlePublishPlanResponse;
    if (!answer.success) {
        throw new Error(answer.error_message);
    }
    return answer;
}

/** The modes a publish states, in the order the options step offers them. */
export type PublishMode = 'upsert' | 'insert_only' | 'replace_all';

/** The same three modes as a list, because a union states no order for a control to draw. */
export const PUBLISH_MODES: readonly PublishMode[] = ['upsert', 'insert_only', 'replace_all'];

/** What a person chose before asking for the run. */
export interface PublishBundleInput {
    readonly bundleCode: string;
    readonly mode: PublishMode;
    readonly publishedBy: string;
    /** The optional members to pull in; the rest of the bundle always runs. */
    readonly optedIn: readonly string[];
}

/**
 * Publishes a bundle, and answers what the service answered.
 *
 * A refusal is an answer and not an exception: the service states why in its own
 * words -- the level that does not admit the caller, the bundle that names no
 * dataset -- and the screen draws that sentence beside the button that asked. Only
 * a transport failure throws.
 */
export async function publishBundle(input: PublishBundleInput): Promise<PublishBundleResponse> {
    const params =
        input.optedIn.length === 0 ? '' : JSON.stringify({ opted_in_datasets: input.optedIn });
    return z
        .object({
            success: z.boolean(),
            error_message: z.string(),
            instance_id: z.string(),
            datasets_dispatched: z.number(),
        })
        .parse(
            await request(`${CPP}/api/v1/dq/publish_bundle`, {
                method: 'POST',
                headers: JSON_HEADERS,
                body: JSON.stringify({
                    bundle_code: input.bundleCode,
                    mode: input.mode,
                    published_by: input.publishedBy,
                    params_json: params,
                }),
            }),
        ) as PublishBundleResponse;
}

/** What a person chose before publishing one dataset from its own page. */
export interface PublishDatasetInput {
    readonly datasetCode: string;
    readonly mode: PublishMode;
    readonly publishedBy: string;
    /**
     * Whether the datasets this one depends on are published with it.
     *
     * The screen states one dataset's destination, so it leaves the closure out:
     * a run that also wrote other datasets would write where this screen does
     * not say, and the bundle rail is the door for a run that carries a closure.
     */
    readonly resolveDependencies: boolean;
}

/**
 * Publishes one dataset, and answers what the service answered.
 *
 * A refusal is an answer and not an exception, as with the bundle verb: the level
 * that does not admit the caller is stated beside the button that asked, in the
 * service's own words. Only a transport failure throws.
 */
export async function publishDataset(input: PublishDatasetInput): Promise<PublishDatasetsResponse> {
    return z
        .object({
            success: z.boolean(),
            message: z.string(),
            instance_id: z.string(),
            datasets_dispatched: z.number(),
        })
        .parse(
            await request(`${CPP}/api/v1/dq/publish_datasets`, {
                method: 'POST',
                headers: JSON_HEADERS,
                body: JSON.stringify({
                    dataset_code: input.datasetCode,
                    mode: input.mode,
                    published_by: input.publishedBy,
                    resolve_dependencies: input.resolveDependencies,
                }),
            }),
        ) as PublishDatasetsResponse;
}

/**
 * The rows one run wrote, one per dataset it dispatched.
 *
 * The log records a row per dataset whatever the outcome, so this is the receipt:
 * the four counts, what the step said, and who ran it. A run whose steps wrote no
 * row answers nothing at all, which is how a screen tells a run with nothing to
 * report from a run that left no record.
 */
export async function readRunPublications(
    instanceId: string,
): Promise<readonly DatasetPublication[]> {
    const page = await request(
        `${CPP}/api/v1/dq/dataset_publications?instance_id=${encodeURIComponent(instanceId)}`,
        { method: 'GET' },
    );
    const answer = z
        .object({
            success: z.boolean(),
            error_message: z.string(),
            publications: z.array(z.looseObject({})),
        })
        .parse(page) as unknown as {
        success: boolean;
        error_message: string;
        publications: readonly DatasetPublication[];
    };
    if (!answer.success) {
        throw new Error(answer.error_message);
    }
    return answer.publications;
}

/**
 * The runs this tenant's log holds, newest first.
 *
 * A run is not a row: the log records one row per dataset per publish, and the
 * server groups them by the instance each row names. This is the read a person
 * starts from, because they remember when a publish ran and not which dataset to
 * ask about. The total is the whole history's, so a page can say how much of it
 * the screen is showing.
 */
export async function readPublicationRuns(
    limit = 50,
    offset = 0,
    instanceId = '',
): Promise<PublicationRunsResponse> {
    const params = new URLSearchParams({ limit: String(limit), offset: String(offset) });
    if (instanceId !== '') {
        params.set('instance_id', instanceId);
    }
    const answer = z
        .object({
            success: z.boolean(),
            error_message: z.string(),
            total: z.number(),
            runs: z.array(z.looseObject({})),
        })
        .parse(
            await request(`${CPP}/api/v1/dq/publication_runs?${params.toString()}`, {
                method: 'GET',
            }),
        ) as unknown as PublicationRunsResponse;
    if (!answer.success) {
        throw new Error(answer.error_message);
    }
    return answer;
}

/**
 * The steps of one run, as the workflow engine holds them.
 *
 * A publish answers the instance it started and nothing else, so this is how a
 * screen follows the run: each step is one dataset, and its status is the one the
 * step's own service answered.
 */
export async function readRunProgress(instanceId: string): Promise<WorkflowProgress> {
    return workflowProgressSchema.parse(
        await request(`${CPP}/api/workflow/${encodeURIComponent(instanceId)}`, { method: 'GET' }),
    );
}

/** The entries of a plan that this run dispatches, in dispatch order. */
export function inTheRun(plan: BundlePublishPlanResponse): readonly BundlePublishPlanEntry[] {
    return plan.entries.filter((entry) => entry.in_run);
}

/**
 * One column of a table's rows, as the store states it.
 *
 * The rows carry their own columns because every artefact family carries
 * different ones, and no screen knows them in advance. A column states its kind
 * as well as its name, because a picture is drawn and a word is printed and
 * neither the name nor the database type says which of the two it is.
 */
export interface DatasetRowColumn {
    readonly name: string;
    readonly type: string;
    readonly kind: DatasetRowColumnKind;
}

/** What a column holds, which decides how its cell is drawn. */
export type DatasetRowColumnKind = 'text' | 'image';

/**
 * Where one image's bytes are served.
 *
 * The server answers the bytes at the type the store holds them at, so the
 * browser draws and caches the picture rather than reading a byte array out of
 * JSON. A route and not a data url: the same flag on six rows is one request.
 */
export function imageSrc(code: string): string {
    return `${CPP}/api/images/by-code/${encodeURIComponent(code)}`;
}

/** One page of a table's rows, with the columns the rows carry. */
export interface DatasetRowsPage {
    readonly columns: readonly DatasetRowColumn[];
    readonly rows: readonly Readonly<Record<string, unknown>>[];
    readonly total: number;
}

/**
 * The tables a dataset stages into.
 *
 * A dataset names one artefact type and the type names a table or a family of
 * them, so this is the list a person reads before picking one table to open.
 * Each table states its own columns and its own staged count: the roster's
 * figure is the family's sum and cannot say which table is empty.
 */
export async function readDatasetTables(datasetCode: string): Promise<readonly DatasetTable[]> {
    const answer = await readContents(datasetCode, '', 0, 0);
    return answer.tables;
}

/**
 * One page of one table's rows.
 *
 * The table is named as the list showed it. The server refuses any name the
 * dataset's own artefact type does not state, so a stale page answers an error
 * rather than another dataset's rows.
 */
export async function readDatasetRows(
    datasetCode: string,
    tableName: string,
    limit = 15,
    offset = 0,
): Promise<DatasetRowsPage> {
    const answer = await readContents(datasetCode, tableName, limit, offset);
    if (answer.page === null) {
        throw new Error(`No rows were read from ${tableName}.`);
    }
    return answer.page;
}

/** The two reads above, as the one operation the server serves. */
async function readContents(
    datasetCode: string,
    tableName: string,
    limit: number,
    offset: number,
): Promise<{ readonly tables: readonly DatasetTable[]; readonly page: DatasetRowsPage | null }> {
    const params = new URLSearchParams({ dataset_code: datasetCode });
    if (tableName !== '') {
        params.set('table_name', tableName);
        params.set('limit', String(limit));
        params.set('offset', String(offset));
    }
    const answer = z
        .object({
            success: z.boolean(),
            error_message: z.string(),
            tables: z.array(z.looseObject({})),
            rows: z.string(),
        })
        .parse(
            await request(`${CPP}/api/v1/dq/dataset_contents?${params.toString()}`, {
                method: 'GET',
            }),
        );
    if (!answer.success) {
        throw new Error(answer.error_message);
    }
    const tables = answer.tables as unknown as readonly DatasetTable[];
    if (tableName === '') {
        return { tables, page: null };
    }
    const page = z
        .object({
            columns: z.array(
                z.object({
                    name: z.string(),
                    type: z.string(),
                    kind: z.enum(['text', 'image']),
                }),
            ),
            rows: z.array(z.record(z.string(), z.unknown())),
            total: z.number(),
        })
        .parse(JSON.parse(answer.rows)) as DatasetRowsPage;
    return { tables, page };
}

/** One staged row as a record: the columns that describe it, and its values. */
export interface DatasetRowRecord {
    readonly columns: readonly DatasetRowColumn[];
    readonly row: Readonly<Record<string, unknown>>;
}

/**
 * What a correction changes, and the reason and commentary it carries.
 *
 * The changes are the artefact's own columns and their new values. The store owns
 * the identity, the version and the provenance, so a change that named one of them
 * is refused by the service rather than silently dropped here.
 */
export interface DatasetRowCorrection {
    readonly datasetCode: string;
    readonly tableName: string;
    readonly rowId: string;
    readonly changes: Readonly<Record<string, unknown>>;
    readonly changeReasonCode: string;
    readonly changeCommentary: string;
}

/**
 * Both row verbs answer the same shape, and the store states its columns and its
 * row as JSON inside the envelope, which is one parse further than the contents
 * read goes. Read here, once, rather than beside each call.
 */
function readRowRecord(answer: {
    readonly columns: string;
    readonly row: string;
}): DatasetRowRecord {
    return {
        columns: z
            .array(
                z.object({ name: z.string(), type: z.string(), kind: z.enum(['text', 'image']) }),
            )
            .parse(JSON.parse(answer.columns)),
        row: z.record(z.string(), z.unknown()).parse(JSON.parse(answer.row)),
    };
}

/**
 * One staged row, as a record.
 *
 * A page read drops the version and the provenance and hands out only the values,
 * so this is the read a row's own editor draws from: a person correcting a value
 * needs to see whether the row is seeded or already corrected.
 */
export async function readDatasetRow(
    datasetCode: string,
    tableName: string,
    rowId: string,
): Promise<DatasetRowRecord> {
    const params = new URLSearchParams({
        dataset_code: datasetCode,
        table_name: tableName,
        row_id: rowId,
    });
    const answer = z
        .object({
            success: z.boolean(),
            error_message: z.string(),
            columns: z.string(),
            row: z.string(),
        })
        .parse(
            await request(`${CPP}/api/v1/dq/dataset_rows?${params.toString()}`, { method: 'GET' }),
        );
    if (!answer.success) {
        throw new Error(answer.error_message);
    }
    return readRowRecord(answer);
}

/**
 * Corrects one staged row, and answers the row as it now stands.
 *
 * The correction changes the staging table and nothing else: the target tables
 * keep the old value until the dataset is published again, which is why the screen
 * that calls this asks for a publish separately rather than implying one.
 *
 * A refusal is thrown in the service's own words -- a reason the vocabulary does
 * not hold, a shared row a tenant may not write, a column the store owns -- so the
 * save states why beside the field the person changed.
 */
export async function updateDatasetRow(input: DatasetRowCorrection): Promise<DatasetRowRecord> {
    const answer = z
        .object({
            success: z.boolean(),
            error_message: z.string(),
            columns: z.string(),
            row: z.string(),
        })
        .parse(
            await request(`${CPP}/api/v1/dq/dataset_rows`, {
                method: 'PUT',
                headers: JSON_HEADERS,
                body: JSON.stringify({
                    dataset_code: input.datasetCode,
                    table_name: input.tableName,
                    row_id: input.rowId,
                    changes: JSON.stringify(input.changes),
                    change_reason_code: input.changeReasonCode,
                    change_commentary: input.changeCommentary,
                }),
            }),
        );
    if (!answer.success) {
        throw new Error(answer.error_message);
    }
    return readRowRecord(answer);
}

/**
 * One dataset's own row and the methodology its values are derived under.
 *
 * The roster answers what a publish does with a dataset and nothing about the
 * dataset itself, so this is the read a dataset's page draws its Details and
 * Provenance tabs from. The methodology is carried with the row rather than
 * fetched beside it, because the dataset names it by id and the two records
 * answer one question.
 *
 * The three classifications stay codes here: the screen paints them from the
 * label catalogue, which is where the deployment states what a code is called
 * and which badge it wears.
 *
 * The whole answer is stated and not only the envelope. A schema that named
 * fewer keys would not fail on a group the server stopped sending: it would
 * return the object with that group dropped, and the page would read through it
 * and take the screen down. Stated in full, a server that disagrees with this
 * client is a refusal the page can show.
 */
const datasetProfileSchema = z.object({
    success: z.boolean(),
    error_message: z.string(),
    record: z.object({
        code: z.string(),
        name: z.string(),
        description: z.string(),
        business_context: z.string(),
        domain_name: z.string(),
        subject_area_name: z.string(),
        catalog_name: z.string(),
    }),
    classification: z.object({
        origin_code: z.string(),
        nature_code: z.string(),
        treatment_code: z.string(),
    }),
    provenance: z.object({
        source_system: z.string(),
        license: z.string(),
        coding_scheme: z.string(),
        upstream_dataset_code: z.string(),
        lineage_depth: z.number(),
        as_of_date: z.string(),
        ingestion_timestamp: z.string(),
    }),
    audit: z.object({
        version: z.number(),
        modified_by: z.string(),
        recorded_at: z.string(),
        change_reason_code: z.string(),
        change_commentary: z.string(),
    }),
    methodology: z.object({
        id: z.string(),
        name: z.string(),
        version: z.number(),
        description: z.string(),
        logic_reference: z.string(),
        implementation_details: z.string(),
    }),
});

/**
 * One artefact type's tables, by the code a dataset names.
 *
 * The preview states the dataset's staging table and its target subject, and it
 * does not state the target tables: those belong to the artefact type, which is
 * a record of its own. The type names one table or a family of them as a
 * comma-separated list, so the destination is read here rather than inferred
 * from the staging table.
 */
export async function readArtefactType(code: string): Promise<ArtefactType | null> {
    const answer = z
        .object({
            result: z.object({
                outcome: z.enum([
                    'ok',
                    'invalid',
                    'denied',
                    'missing',
                    'conflict',
                    'unavailable',
                    'failed',
                ]),
                code: z.string(),
                message: z.string(),
                fields: z.array(z.looseObject({})),
            }),
            artefact_type: z
                .looseObject({
                    code: z.string(),
                    artefact_table: z.string().nullable(),
                    target_table: z.string().nullable(),
                    target_subject: z.string().nullable(),
                })
                .nullable(),
        })
        .parse(
            await request(`${CPP}/api/v1/dq/artefact_types/${encodeURIComponent(code)}`, {
                method: 'GET',
            }),
        );
    if (answer.result.outcome !== 'ok') {
        throw new Error(answer.result.message);
    }
    return answer.artefact_type as unknown as ArtefactType | null;
}

/**
 * What publishing one dataset would do, and whether this caller may start it.
 *
 * The roster answers the same facts for a bundle's members; this answers them for
 * one dataset, so a dataset's own page states its readiness without reading a
 * whole bundle. The level is the carrying bundle's, because a dataset has none of
 * its own.
 */
export async function readDatasetPreview(datasetCode: string): Promise<DatasetPreviewResponse> {
    const answer = z
        .object({
            success: z.boolean(),
            error_message: z.string(),
            dataset_code: z.string(),
            dataset_name: z.string(),
            artefact_type: z.string(),
            artefact_table: z.string(),
            target_subject: z.string(),
            has_dataset: z.boolean(),
            has_artefact_type: z.boolean(),
            staged_count: z.number(),
            is_publishable: z.boolean(),
            bundle_code: z.string(),
            level: z.string(),
            caller_may_publish: z.boolean(),
        })
        .parse(
            await request(
                `${CPP}/api/v1/dq/dataset_preview?dataset_code=${encodeURIComponent(datasetCode)}`,
                { method: 'GET' },
            ),
        ) as unknown as DatasetPreviewResponse;
    if (!answer.success) {
        throw new Error(answer.error_message);
    }
    return answer;
}

export async function readDatasetProfile(datasetCode: string): Promise<DatasetProfileResponse> {
    const answer = datasetProfileSchema.parse(
        await request(
            `${CPP}/api/v1/dq/dataset_profile?dataset_code=${encodeURIComponent(datasetCode)}`,
            { method: 'GET' },
        ),
    );
    if (!answer.success) {
        throw new Error(answer.error_message);
    }
    return answer;
}
