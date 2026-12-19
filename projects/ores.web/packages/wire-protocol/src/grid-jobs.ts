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
import { nullableWireTimestampSchema, wireTimestampSchema } from './time.js';

/**
 * The batches, workunits and results of the compute grid, as the Jobs tab and
 * the job page read them.
 *
 * Every read is the entity's own generated read, so the compute service checks
 * the entity's read code and the row-level policy narrows what the session
 * sees. Nothing here widens a read or names a tenant.
 *
 * The service states an unset value in the record's own type: the nil uuid
 * for an id, an empty string for text, and the epoch for an instant. A view
 * states none of these. It states `null`, so a screen cannot read an unset
 * value as a real one.
 */

const text = z.string().default('');

/**
 * One batch as a screen reads it.
 *
 * A batch made by a report run names the run in its External Ref, as an id. When the
 * session may read that run, `report_run_name` is the run's name, so a screen reads
 * the batch by what made it. `party_name` is the party's name when the session knows
 * the party. Both are `null` when the session cannot say, and a screen then falls
 * back on the External Ref or the id.
 */
export const batchViewSchema = z.object({
    id: z.string(),
    external_ref: z.string(),
    report_run_name: z.string().nullable(),
    party_id: z.string().nullable(),
    party_name: z.string().nullable(),
    status: z.string(),
    modified_by: z.string(),
    recorded_at: wireTimestampSchema,
});
export type BatchView = z.infer<typeof batchViewSchema>;

/** One workunit as a screen reads it. */
export const workunitViewSchema = z.object({
    id: z.string(),
    batch_id: z.string(),
    app_version_id: z.string(),
    input_uri: z.string(),
    config_uri: z.string().nullable(),
    priority: z.int(),
    target_redundancy: z.int(),
    canonical_result_id: z.string().nullable(),
    modified_by: z.string(),
    recorded_at: wireTimestampSchema,
});
export type WorkunitView = z.infer<typeof workunitViewSchema>;

/**
 * One result as a screen reads it.
 *
 * `host_hidden` says the session may not read the node, so a screen states
 * that rather than the node not yet being known. A run in flight has no node
 * and no output yet, and states `null` for both. `started_at` is when a node
 * took the run, by the server's clock, and `duration_ms` is how long the engine
 * ran by the node's clock. Each is `null` when unknown, which a screen never
 * reads as zero.
 */
export const resultViewSchema = z.object({
    id: z.string(),
    workunit_id: z.string(),
    host_id: z.string().nullable(),
    host_hidden: z.boolean(),
    server_state: z.int(),
    outcome: z.int(),
    output_uri: z.string().nullable(),
    error_message: z.string().nullable(),
    received_at: nullableWireTimestampSchema,
    started_at: nullableWireTimestampSchema,
    duration_ms: z.int().nonnegative().nullable(),
    modified_by: z.string(),
    recorded_at: wireTimestampSchema,
});
export type ResultView = z.infer<typeof resultViewSchema>;

/** A page of rows with the count of everything the read matches. */
const pageOf = <Row extends z.ZodType>(row: Row) =>
    z.object({
        read_at: wireTimestampSchema,
        rows: z.array(row),
        total: z.int().nonnegative(),
        offset: z.int().nonnegative(),
        limit: z.int().positive(),
    });

export const batchPageSchema = pageOf(batchViewSchema);
export const workunitPageSchema = pageOf(workunitViewSchema);
export const resultPageSchema = pageOf(resultViewSchema);
export type BatchPage = z.infer<typeof batchPageSchema>;
export type WorkunitPage = z.infer<typeof workunitPageSchema>;
export type ResultPage = z.infer<typeof resultPageSchema>;
