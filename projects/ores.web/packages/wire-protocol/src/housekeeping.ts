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

import { z } from 'zod';
import {
    type StoreBound,
    type StoreBoundAction,
    type StoreLastRun,
    type StoreSample,
    type StoreSize,
} from './generated/scheduler/protocol/scheduling_operations_protocol.js';

// The rows the read answers with are the service's own generated types, re-stated
// here so a screen imports a store from the module that reads it.
export type { StoreBound, StoreSample };
import { nullableWireTimestampSchema, wireTimestampSchema } from './time.js';

/**
 * The stores the installation keeps, as the housekeeping screen reads them.
 *
 * The read is the bounds view: the database states whether a store is bounded,
 * what bounds it and what its last run did, and nothing here infers a bound from
 * a policy's presence. That matters because a policy whose action the sweep
 * cannot perform reads as a bound and is not one, and a screen that decided
 * boundedness itself would have to hold the same rule about which actions run —
 * a rule the view already owns.
 *
 * The read answers every store at once and pages nothing: an installation keeps
 * a dozen stores and the screen shows them together, because comparing them is
 * the question it exists to answer.
 */

const text = z.string().default('');

/** What bounds one store, and whether the mechanism it names applies today. */
const storeBoundActionSchema = z.object({
    action: z.string().nullable().default(null),
    retention_days: z.int().positive().nullable().default(null),
    cadence_hours: z.int().positive().nullable().default(null),
    policy_code: z.string().nullable().default(null),
    policy_enabled: z.boolean().default(false),
    policy_version: z.int().nonnegative().default(0),
    policy_description: z.string().nullable().default(null),
    /*
     * Kept as the read's own word rather than a union: which mechanisms exist is
     * the server's answer, and a word it gains reaches the screen instead of
     * failing the parse.
     */
    mechanism: text,
    bounded_now: z.boolean().default(false),
}) satisfies z.ZodType<StoreBoundAction>;

/** What the bound last did, in the run's own words. */
const storeLastRunSchema = z.object({
    outcome: z.string().nullable().default(null),
    ran_at: nullableWireTimestampSchema.default(null),
    removed: z.int().nonnegative().default(0),
    detail: z.string().nullable().default(null),
}) satisfies z.ZodType<StoreLastRun>;

/** What the store held when it was last measured, or no measurement at all. */
const storeSizeSchema = z.object({
    size_bytes: z.int().nonnegative().default(0),
    measure_count: z.int().nonnegative().default(0),
    sampled_at: nullableWireTimestampSchema.default(null),
}) satisfies z.ZodType<StoreSize>;

/** One store, with what bounds it, what it last did and how large it is. */
export const storeBoundSchema = z.object({
    code: z.string(),
    display_name: text,
    description: text,
    owner_component: text,
    target_kind: text,
    target: text,
    time_column: z.string().nullable().default(null),
    measure_kind: z.string().nullable().default(null),
    bound_kind: text,
    bound: storeBoundActionSchema,
    last_run: storeLastRunSchema,
    size: storeSizeSchema,
}) satisfies z.ZodType<StoreBound>;

/** One measurement of one store, at the instant it was taken. */
export const storeSampleSchema = z.object({
    sampled_at: wireTimestampSchema,
    size_bytes: z.int().nonnegative().default(0),
    measure_count: z.int().nonnegative().default(0),
});

/**
 * The horizons a store's series is read over.
 *
 * The sampler writes one point an hour, so an hour holds at most one point, a day
 * 24 and a week 168. The screen offers these rather than a count of points,
 * because a count would move the window whenever the sampler's cadence changed.
 */
export const STORE_RANGES = ['1h', '24h', '7d'] as const;

export type StoreRange = (typeof STORE_RANGES)[number];

/**
 * What the browser reads from the housekeeping list: every store as the read
 * answered it, with the moment the gateway asked.
 *
 * The moment is the gateway's clock, not the browser's, so a screen that says how
 * long ago a store was measured is stating the deployment's age.
 */
export const storeBoundsViewSchema = z.object({
    read_at: nullableWireTimestampSchema.default(null),
    rows: z.array(storeBoundSchema).default([]),
});

export type StoreBoundsView = z.infer<typeof storeBoundsViewSchema>;

/**
 * One store's series, as the store's own page draws it.
 *
 * The window is the read's own answer, so the plot's axis states the horizon the
 * installation measured and not the one the browser's clock would guess.
 */
export const storeSamplesViewSchema = z.object({
    store_code: z.string().default(''),
    samples: z.array(storeSampleSchema).default([]),
    from_at: nullableWireTimestampSchema.default(null),
    to_at: nullableWireTimestampSchema.default(null),
});

export type StoreSamplesView = z.infer<typeof storeSamplesViewSchema>;

/**
 * One measurement of the installation's own capacity.
 *
 * The size is the database's, the free space is the filesystem's, and both travel
 * with the database and host they describe: the same database on a small
 * partition and on a large one are different problems.
 */
export const capacitySampleSchema = z.object({
    sampled_at: wireTimestampSchema,
    database_name: text,
    host_name: text,
    measured_path: text,
    database_bytes: z.int().nonnegative().default(0),
    disk_free_bytes: z.int().nonnegative().nullable().default(null),
    disk_total_bytes: z.int().nonnegative().nullable().default(null),
    note: text,
});

export type CapacitySample = z.infer<typeof capacitySampleSchema>;

/** The installation's capacity over a window, and the window the read covered. */
export const capacityViewSchema = z.object({
    samples: z.array(capacitySampleSchema).default([]),
    from_at: nullableWireTimestampSchema.default(null),
    to_at: nullableWireTimestampSchema.default(null),
});

export type CapacityView = z.infer<typeof capacityViewSchema>;

/**
 * One relation the installation holds, its size, and the store that names it.
 *
 * A relation with no store code is one the catalogue does not name: nothing
 * measures it, nothing bounds it, and the housekeeping list does not carry it.
 * That is the fact this read exists to state.
 */
/** One measurement of one relation's size, for the plot the tables screen draws. */
export const relationSizePointSchema = z.object({
    sampled_at: wireTimestampSchema,
    size_bytes: z.int().nonnegative().default(0),
});

export const largestRelationSchema = z.object({
    relation_name: text,
    size_bytes: z.int().nonnegative().default(0),
    store_code: z.string().nullable().default(null),
    growth_bytes: z.int().nullable().default(null),
    points: z.array(relationSizePointSchema).default([]),
});

export type LargestRelation = z.infer<typeof largestRelationSchema>;

/** The largest relations, and what the read covered: the database and the count. */
export const largestRelationsViewSchema = z.object({
    success: z.boolean().default(true),
    message: text,
    rows: z.array(largestRelationSchema).default([]),
    database_bytes: z.int().nonnegative().default(0),
    relation_count: z.int().nonnegative().default(0),
    read_at: nullableWireTimestampSchema.default(null),
    from_at: nullableWireTimestampSchema.default(null),
    to_at: nullableWireTimestampSchema.default(null),
});

export type LargestRelationsView = z.infer<typeof largestRelationsViewSchema>;

/**
 * What a person sends to change a store's bound, beside the reason for it.
 *
 * The three numbers are the decision; the reason is the audit trail. The store,
 * the target and the action are not here because they are not the form's to say.
 */
export const storeBoundWriteSchema = z
    .object({
        enabled: z.boolean(),
        retention_days: z.int().positive().max(3650),
        cadence_hours: z.int().positive().max(8760),
        reason_code: z.string().trim().min(1).max(100),
        commentary: z.string().max(2000).default(''),
    })
    .strict();

export type StoreBoundWrite = z.infer<typeof storeBoundWriteSchema>;

/** What a write answers: whether it happened, and what the server said when it did not. */
export const storeBoundResultSchema = z.object({
    success: z.boolean().default(false),
    message: text,
    outcome: z.string().default(''),
});

export type StoreBoundResult = z.infer<typeof storeBoundResultSchema>;
