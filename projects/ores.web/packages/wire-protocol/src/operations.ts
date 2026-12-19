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
import { partySummarySchema } from './domain.js';
import {
    type ServiceDbAccess,
    type ServiceDetails,
    type ServiceGrant,
    type ServiceRosterSlot,
    type ServiceSecretRef,
    type ServiceSummary,
} from './generated/telemetry/protocol/service_samples_protocol.js';

export type {
    ServiceDbAccess,
    ServiceDetails,
    ServiceGrant,
    ServiceSecretRef,
    ServiceSummary,
} from './generated/telemetry/protocol/service_samples_protocol.js';
import {
    type NodeSeriesNode,
    type NodeStatsSummary,
} from './generated/compute/protocol/telemetry_protocol.js';
import {
    type NatsServerSample,
    type NatsStreamSample,
} from './generated/telemetry/protocol/nats_samples_protocol.js';
import { type TelemetryLogEntry } from './generated/telemetry/protocol/logs_protocol.js';
import {
    type GetWorkflowStepsResponse,
    type WorkflowStepSummary as WireWorkflowStepSummary,
} from './generated/workflow/protocol/workflow_protocol.js';
import { nullableWireTimestampSchema, wireTimestampSchema } from './time.js';
const text = z.string().default('');

/** Re-exported so callers can validate a party in isolation. */
export { partySummarySchema };

/** The seven outcomes a request can end in. */
export const outcomeSchema = z.enum([
    'ok',
    'invalid',
    'denied',
    'missing',
    'conflict',
    'unavailable',
    'failed',
]);

/** One field a request got wrong, named so the caller can act on it. */
export const fieldFailureSchema = z.object({
    field: z.string().default(''),
    code: z.string().default(''),
    message: z.string().default(''),
});

/**
 * The result as a form reads it, field failures whole.
 *
 * A form branches on the field and the code, as the profile screen does with
 * `field_not_self_writable`, so the failures the envelope above drops are
 * kept here.
 */
export const decidedResultSchema = z.object({
    outcome: outcomeSchema,
    code: z.string().default(''),
    message: z.string().default(''),
    fields: z.array(fieldFailureSchema).default([]),
});

/**
 * A starting point as the interface reads it.
 *
 * The three reads behind it are composed into one shape, because the screen
 * that chooses a starting point shows the profile, the steps it orders and
 * the form it declares at once, and a browser that joined three replies would
 * be holding the profile's structure itself. The names are camelCase from
 * here on: this is the shape the browser parses, not the wire.
 */
export const seedProfileChoiceSchema = z.object({
    code: z.string(),
    name: z.string(),
    summary: z.string().default(''),
    audience: z.string().default(''),
    bullets: z.array(z.string()).default([]),
    tenant: z.object({
        name: z.string().default(''),
        code: z.string().default(''),
        hostname: z.string().default(''),
        adminUsername: z.string().default(''),
        adminEmail: z.string().default(''),
    }),
    inheritsAdminPassword: z.boolean().default(false),
    forcePasswordChange: z.boolean().default(false),
    order: z.int().default(0),
    steps: z
        .array(
            z.object({
                kind: z.string(),
                order: z.int().default(0),
            }),
        )
        .default([]),
    parameters: z
        .array(
            z.object({
                name: z.string(),
                label: z.string().default(''),
                dataType: z.string().default('string'),
                choices: z.array(z.string()).default([]),
                defaultValue: z.string().default(''),
                required: z.boolean().default(false),
                hint: z.string().default(''),
                order: z.int().default(0),
            }),
        )
        .default([]),
});

export type SeedProfileChoice = z.infer<typeof seedProfileChoiceSchema>;

/** The body of the browser's starting-point read. */
export const seedProfilesResponseSchema = z.object({
    profiles: z.array(seedProfileChoiceSchema).default([]),
});

/**
 * One legal entity a deployment can start a tenant from, as a screen reads it.
 *
 * The read behind it matches the root legal entities the deployment holds
 * against what a person typed, and this is the part of that answer a screen
 * needs: the LEI that names the entity, the name a person recognises it by, the
 * country it is registered in, and how many parties its hierarchy would create,
 * which is the work choosing it starts.
 */
export const leiEntityChoiceSchema = z.object({
    lei: z.string().default(''),
    legalName: z.string().default(''),
    country: z.string().default(''),
    partyCount: z.number().default(0),
});

export type LeiEntityChoice = z.infer<typeof leiEntityChoiceSchema>;

/** The body of the browser's legal-entity read. */
export const leiEntitiesResponseSchema = z.object({
    entities: z.array(leiEntityChoiceSchema).default([]),
});

/**
 * A request to add one party of the caller's own tenant.
 *
 * The legal name is what the party is called and the short code is what people
 * type to reach it. The LEI is carried only when the party was built from a
 * legal entity the deployment holds: a party that is not one of them has no
 * LEI, and an empty value is what says so rather than a flag beside it.
 *
 * The starting point is not here. A party's data is the deployment's own, the
 * profiles that state it are the system tenant's rows, and a tenant
 * administrator reads only its own; the service that holds both is the one that
 * decides which stage a party is published by.
 */
export const provisionPartyRequestSchema = z.object({
    fullName: z.string().min(1),
    shortCode: z.string().min(1),
    lei: z.string().default(''),
});

export type ProvisionPartyRequest = z.infer<typeof provisionPartyRequestSchema>;

/**
 * What adding a party answered, as the interface reads it.
 *
 * The party exists and the run that publishes its data exists by the time this
 * answers, so both identifiers travel: the party is what the screen names and
 * the run is what it follows.
 */
export const provisionPartyResultSchema = z.object({
    success: z.boolean().default(false),
    message: z.string().default(''),
    instanceId: z.string().default(''),
    partyId: z.string().default(''),
});

export type ProvisionPartyResult = z.infer<typeof provisionPartyResultSchema>;

/**
 * A request to provision one tenant from a starting point.
 *
 * The profile's parameters travel as a list of `name=value` entries, because
 * the shell fills them from one command line; the browser holds them as a map
 * keyed by parameter name, which is what its form produces.
 * `toProvisionTenantCommand` is the one place the two meet.
 *
 * The tenant's type is not here. It is the profile's, and a request that named
 * it would be a second starting point beside the one the person chose.
 */
export const provisionTenantRequestSchema = z.object({
    profileCode: z.string().min(1),
    tenantCode: z.string().min(1),
    tenantName: z.string().min(1),
    tenantHostname: z.string().min(1),
    tenantDescription: z.string().default(''),
    adminUsername: z.string().min(1),
    adminEmail: z.string().min(1),
    adminPassword: z.string().min(1),
    parameters: z.record(z.string(), z.string()).default({}),
});

export type ProvisionTenantRequest = z.infer<typeof provisionTenantRequestSchema>;

/**
 * What the provision verb answered, as the interface reads it.
 *
 * The instance id is what the journey follows: the steps the profile orders run
 * after the answer, and the progress read names them by this id.
 *
 * `success` defaults to false, so a reply that arrives without the field reads
 * as a failure the caller can see rather than a success nobody has checked.
 */
export const provisionTenantResultSchema = z.object({
    success: z.boolean().default(false),
    message: z.string().default(''),
    instanceId: z.string().default(''),
    tenantId: z.string().default(''),
    accountId: z.string().default(''),
});

export type ProvisionTenantResult = z.infer<typeof provisionTenantResultSchema>;

/**
 * One line of the rail a person watching a run reads.
 *
 * The engine's own summary of a step, mirrored: the operation's name, the
 * state it is in, the error it carries when it failed, and one log entry per
 * item it could not do cleanly. `status` is the state's name rather than an
 * id, because the state machine's names are what the server answers and a
 * client that mapped them would be a second place for the machine to live.
 */
export const workflowStepSummarySchema = z.object({
    id: z.string().default(''),
    name: z.string().default(''),
    /*
     * The step's name and description in a person's words, as the run's own
     * definition declared them. Both default to empty, because an instance
     * started before a step had words carries none and the name stands in.
     */
    label: z.string().default(''),
    description: z.string().default(''),
    status: z.string().default(''),
    step_index: z.number().int().default(0),
    created_at: wireTimestampSchema,
    started_at: nullableWireTimestampSchema,
    completed_at: nullableWireTimestampSchema,
    error: z.string().default(''),
    /*
     * The answer the step's own service gave, as the engine stored it. It is a
     * string and not an object here: the shape belongs to the step's kind, and
     * a screen that understands a kind reads it.
     */
    result_json: z.string().default(''),
    log: z
        .array(
            z.object({
                level: z.string().default('info'),
                message: z.string().default(''),
                context: z.string().default(''),
            }),
        )
        .default([]),
    /**
     * The progress a running step last reported, and its counts when it
     * counts. Empty when the step is not running or reported none.
     */
    progress: z.string().default(''),
    progress_done: z.number().int().nullable().default(null),
    progress_total: z.number().int().nullable().default(null),
}) satisfies z.ZodType<WireWorkflowStepSummary>;

export type WorkflowStepSummary = z.infer<typeof workflowStepSummarySchema>;

/**
 * A run as the progress read answers it.
 *
 * `status` names the run's state, `step_count` says how many it declared, and
 * `steps` holds one summary per step the run has materialised. There is no
 * current step, because a graph run may have several in flight at once.
 * `success` defaults to false, so an answer that arrives without it reads as a
 * failure the caller can see.
 */
export const workflowProgressSchema = z.object({
    success: z.boolean().default(false),
    message: z.string().default(''),
    status: z.string().default(''),
    error: z.string().default(''),
    step_count: z.number().int().default(0),
    steps: z.array(workflowStepSummarySchema).default([]),
}) satisfies z.ZodType<GetWorkflowStepsResponse>;

export type WorkflowProgress = z.infer<typeof workflowProgressSchema>;

/** What the retry answered, as the interface reads it. */
export const retryWorkflowInstanceResultSchema = z.object({
    success: z.boolean().default(false),
    message: z.string().default(''),
    instanceId: z.string().default(''),
    stepIndex: z.number().int().default(-1),
    stepName: z.string().default(''),
});

export type RetryWorkflowInstanceResult = z.infer<typeof retryWorkflowInstanceResultSchema>;

/**
 * The rules a password must satisfy, as the server states them.
 *
 * A screen shows these rules before anybody has signed in, so the read needs
 * no session. The rules live in the server's validator and nowhere else: a
 * client that states them states the server's record rather than a copy of it.
 */
export const passwordPolicySchema = z.object({
    success: z.boolean().default(false),
    message: z.string().default(''),
    minLength: z.number().int().default(0),
    requireUppercase: z.boolean().default(false),
    requireLowercase: z.boolean().default(false),
    requireDigit: z.boolean().default(false),
    requireSpecial: z.boolean().default(false),
    specialChars: z.string().default(''),
});

export type PasswordPolicy = z.infer<typeof passwordPolicySchema>;

/** One expected instance as the roster read answers it. */
export const serviceRosterSlotSchema = z.object({
    service_name: z.string(),
    display_name: text,
    description: text,
    service_account: z.string().nullable().default(null),
    /* No default: two omitted slots would collide on a list key. */
    slot: z.int().nonnegative(),
    /*
     * Running, lost or missing, in the read's own words. It stays a string
     * here: which words are the installation's is the screen's question, and
     * a word the read gains reaches the screen rather than failing the parse.
     * It has no default either, because an omitted state renders as an empty
     * tag that states nothing.
     */
    state: z.string(),
    instance_id: z.string().nullable().default(null),
    host_id: z.string().nullable().default(null),
    version: z.string().nullable().default(null),
    sampled_at: nullableWireTimestampSchema,
}) satisfies z.ZodType<ServiceRosterSlot>;

/**
 * One roster row as the browser reads it: the expected instance, and how long
 * ago it last reported.
 *
 * The age is marked by the gateway, which holds the same clock the samples were
 * stored against; a browser that subtracted from its own clock would state an
 * age the deployment never measured.
 */
export const serviceRosterRowSchema = serviceRosterSlotSchema.extend({
    age_seconds: z.int().nonnegative().nullable().default(null),
});

export type ServiceRosterRow = z.infer<typeof serviceRosterRowSchema>;

/** The body of the browser's services read. */
export const serviceRosterViewSchema = z.object({
    rows: z.array(serviceRosterRowSchema).default([]),
});

/**
 * One catalogue entry, with the rows the registry states for it.
 *
 * The read names one service and answers with the entry and its child rows:
 * its dependencies, the prefixes its database role may reach, its database
 * access and the secret references it reads. A name the catalogue does not
 * carry answers with no service, which the screen states rather than treating
 * as a failed read.
 */
export const serviceGrantSchema = z.object({
    grant_kind: z.string(),
    prefix: z.string(),
    comment: text,
}) satisfies z.ZodType<ServiceGrant>;

export const serviceDbAccessSchema = z.object({
    psql_var: z.string(),
    env_key: z.string(),
    iam_role: z.string(),
    account_var: z.string().nullable().default(null),
}) satisfies z.ZodType<ServiceDbAccess>;

export const serviceSecretRefSchema = z.object({
    ref_kind: z.string(),
    name: z.string(),
}) satisfies z.ZodType<ServiceSecretRef>;

export const serviceDetailsSchema = z.object({
    service_name: z.string(),
    display_name: text,
    description: text,
    summary: text,
    email: text,
    replicas: z.int().positive(),
    enabled: z.boolean(),
    runtime: text,
    entry_point: text,
    service_account: z.string().nullable().default(null),
    vault_consumer: z.string().nullable().default(null),
    password_secret: z.string().nullable().default(null),
    dependencies: z.array(z.string()).default([]),
    grants: z.array(serviceGrantSchema).default([]),
    db_access: serviceDbAccessSchema.nullable().default(null),
    secret_refs: z.array(serviceSecretRefSchema).default([]),
}) satisfies z.ZodType<ServiceDetails>;

/** The body of the browser's catalogue-entry read. */
export const serviceDetailsViewSchema = z.object({
    service: serviceDetailsSchema.nullable().default(null),
});

/**
 * The catalogue list: every entry the registry describes, enabled or not.
 *
 * The list answers one row per service, ordered by the name a person reads, so
 * the screen opens on something to choose from. A disabled entry keeps its row:
 * the catalogue describes a process the installation chose not to run.
 */
export const serviceSummarySchema = z.object({
    service_name: z.string(),
    display_name: text,
    description: text,
    enabled: z.boolean(),
    replicas: z.int().positive(),
}) satisfies z.ZodType<ServiceSummary>;

/** The body of the browser's catalogue list read. */
export const serviceCatalogueViewSchema = z.object({
    services: z.array(serviceSummarySchema).default([]),
});

/** One node's measurements, as the grid read answers them. */
export const nodeSummarySchema = z.object({
    host_id: z.string(),
    machine: text,
    tasks_completed: z.int().nonnegative().default(0),
    tasks_failed: z.int().nonnegative().default(0),
    tasks_since_last: z.int().nonnegative().default(0),
    avg_task_duration_ms: z.int().nonnegative().default(0),
    max_task_duration_ms: z.int().nonnegative().default(0),
    input_bytes_fetched: z.int().nonnegative().default(0),
    output_bytes_uploaded: z.int().nonnegative().default(0),
    seconds_since_hb: z.int().nonnegative().default(0),
}) satisfies z.ZodType<NodeStatsSummary>;

/**
 * One column of a series: a count per bucket, or per node and bucket.
 *
 * A reply that leaves a column out is an empty column, never a column of made-up
 * zeros, because the `samples` column says which cells hold a sample at all.
 */
const countColumn = z.array(z.int().nonnegative()).default([]);

/** The ranges the grid series screen offers, and the bucket each one reads at. */
export const SERIES_RANGES = ['1h', '24h', '7d'] as const;
export type SeriesRange = (typeof SERIES_RANGES)[number];

/** The columns of a grid series: one count per bucket, named as the grid sample names them. */
const gridSeriesColumns = {
    samples: countColumn,
    total_hosts: countColumn,
    online_hosts: countColumn,
    idle_hosts: countColumn,
    results_inactive: countColumn,
    results_unsent: countColumn,
    results_in_progress: countColumn,
    results_done: countColumn,
    total_workunits: countColumn,
    total_batches: countColumn,
    active_batches: countColumn,
    outcomes_success: countColumn,
    outcomes_client_error: countColumn,
    outcomes_no_reply: countColumn,
};

/** One group of the usage: a tenant or a party, with its counts and its share of the grid. */
export const gridUsageGroupSchema = z.object({
    key: text,
    /** What a person reads: the tenant's or party's name, or none when it could not be named. */
    name: text.nullable().default(null),
    batches: z.int().nonnegative(),
    workunits: z.int().nonnegative(),
    results: z.int().nonnegative(),
    results_unsent: z.int().nonnegative(),
    results_in_progress: z.int().nonnegative(),
    results_done: z.int().nonnegative(),
    outcomes_success: z.int().nonnegative(),
    outcomes_failed: z.int().nonnegative(),
    /**
     * Seconds the oldest waiting result of the group has waited, 0 when none waits.
     * It defaults to 0 so that a compute service that predates the field still serves the view.
     */
    oldest_unsent_seconds: z.int().nonnegative().default(0),
    /** This group's results as a fraction of every result in the view, 0 when there are none. */
    share: z.number().min(0).max(1),
    /** True when the group could not be read, so its counts are not zero but unknown. */
    unavailable: z.boolean().default(false),
});

export type GridUsageGroup = z.infer<typeof gridUsageGroupSchema>;

/**
 * The usage as the gateway serves it: one group for each tenant or party, with the
 * names joined on and each group's share of the results.
 */
export const gridUsageViewSchema = z.object({
    read_at: nullableWireTimestampSchema,
    group_kind: z.enum(['tenant', 'party']),
    groups: z.array(gridUsageGroupSchema).default([]),
});

export type GridUsageView = z.infer<typeof gridUsageViewSchema>;

/** One node that reported in the range. */
export const nodeSeriesNodeSchema = z.object({
    host_id: z.string(),
    machine: text,
}) satisfies z.ZodType<NodeSeriesNode>;

/**
 * The columns of a node series. Each holds nodes times buckets entries,
 * row-major: the cell of node i in bucket j is at i times `bucket_count` plus j.
 */
const nodeSeriesColumns = {
    samples: countColumn,
    tasks_completed: countColumn,
    tasks_failed: countColumn,
    tasks_since_last: countColumn,
    avg_task_duration_ms: countColumn,
    max_task_duration_ms: countColumn,
    input_bytes_fetched: countColumn,
    output_bytes_uploaded: countColumn,
};

/** A node of the series as the browser reads it: the wire node and the host registry's name for it. */
export const gridSeriesNodeSchema = nodeSeriesNodeSchema.extend({
    host: text.nullable().default(null),
});

/**
 * The grid series as the browser reads it: both series on one time axis.
 *
 * The gateway joins the host registry onto the nodes, so a node carries the name a
 * person reads, or none when no host names it. `read_at` is the deployment's
 * clock at the read, because a browser stamping its own would date the reading
 * by a clock the deployment never used.
 */
export const gridSeriesViewSchema = z.object({
    read_at: nullableWireTimestampSchema,
    range: z.enum(SERIES_RANGES),
    start_time: wireTimestampSchema,
    bucket_seconds: z.int().nonnegative().default(0),
    bucket_count: z.int().nonnegative().default(0),
    grid: z.object(gridSeriesColumns),
    nodes: z.object({
        list: z.array(gridSeriesNodeSchema).default([]),
        ...nodeSeriesColumns,
    }),
});

export type GridSeriesView = z.infer<typeof gridSeriesViewSchema>;

/**
 * One node row as the browser reads it: the measurements, the hostname, and the
 * runner that reports for the node.
 *
 * The runner fields are folded onto the node rather than listed beside it,
 * because one runner runs on each machine, so a second table would restate the
 * node rows in another order. A node whose slot no instance fills keeps its row
 * with the missing state and no instance or version.
 */
export const gridNodeRowSchema = nodeSummarySchema.extend({
    host: text.nullable().default(null),
    cpu_count: z.int().nonnegative().default(0),
    ram_mb: z.int().nonnegative().default(0),
    instance_id: z.string().nullable().default(null),
    state: z.string().default('missing'),
    version: z.string().nullable().default(null),
});

export type GridNodeRow = z.infer<typeof gridNodeRowSchema>;

/** The body of the browser's grid read. */
export const gridViewSchema = z.object({
    sampled_at: nullableWireTimestampSchema,
    total_hosts: z.int().nonnegative().default(0),
    online_hosts: z.int().nonnegative().default(0),
    idle_hosts: z.int().nonnegative().default(0),
    total_workunits: z.int().nonnegative().default(0),
    total_batches: z.int().nonnegative().default(0),
    active_batches: z.int().nonnegative().default(0),
    outcomes_success: z.int().nonnegative().default(0),
    outcomes_client_error: z.int().nonnegative().default(0),
    outcomes_no_reply: z.int().nonnegative().default(0),
    nodes: z.array(gridNodeRowSchema).default([]),
});

export type GridView = z.infer<typeof gridViewSchema>;

/** One server sample. The counters run since the NATS server started. */
export const natsServerSampleSchema = z.object({
    sampled_at: wireTimestampSchema,
    in_msgs: z.int().nonnegative().default(0),
    out_msgs: z.int().nonnegative().default(0),
    in_bytes: z.int().nonnegative().default(0),
    out_bytes: z.int().nonnegative().default(0),
    connections: z.int().nonnegative().default(0),
    mem_bytes: z.int().nonnegative().default(0),
    slow_consumers: z.int().nonnegative().default(0),
}) satisfies z.ZodType<NatsServerSample>;

/** One stream sample: what a stream stored, and its active consumers. */
export const natsStreamSampleSchema = z.object({
    sampled_at: wireTimestampSchema,
    stream_name: z.string(),
    messages: z.int().nonnegative().default(0),
    bytes: z.int().nonnegative().default(0),
    consumer_count: z.int().nonnegative().default(0),
}) satisfies z.ZodType<NatsStreamSample>;

/**
 * The message bus as the browser reads it.
 *
 * The server samples arrive newest first, exactly as the read orders them, so
 * the vitals take the first and the movement across the range takes the last.
 * The stream rows carry the newest sample of each stream the route read, one
 * row per stream, because the read that lists the streams does not exist yet.
 */
export const busViewSchema = z.object({
    sampled_at: nullableWireTimestampSchema,
    samples: z.array(natsServerSampleSchema).default([]),
    streams: z.array(natsStreamSampleSchema).default([]),
});

export type BusView = z.infer<typeof busViewSchema>;

/** One stored entry, exactly as the read answers it. */
export const telemetryLogEntrySchema = z.object({
    id: z.string(),
    timestamp: wireTimestampSchema,
    source: z.string(),
    source_name: text,
    session_id: z.string().nullable().default(null),
    account_id: z.string().nullable().default(null),
    level: text,
    component: text,
    message: text,
    tag: text,
    recorded_at: wireTimestampSchema,
}) satisfies z.ZodType<TelemetryLogEntry>;

/**
 * The logs as the browser reads them.
 *
 * The entries travel as the read answers them, newest first, beside the limit
 * and the offset that produced the page and the total the filter matches. The
 * read time is the deployment's, stamped by the gateway, because a browser that
 * stamped its own would date the reading by a clock the deployment never used.
 */
export const logsViewSchema = z.object({
    read_at: nullableWireTimestampSchema,
    entries: z.array(telemetryLogEntrySchema).default([]),
    total: z.int().nonnegative().default(0),
    limit: z.int().positive().default(100),
    offset: z.int().nonnegative().default(0),
});

export type LogsView = z.infer<typeof logsViewSchema>;

/**
 * The histogram as the browser reads it.
 *
 * The read time is the deployment's, stamped by the gateway, for the same reason
 * the log list carries it: a browser's own clock would date the reading by a
 * time the deployment never measured.
 */
export const logsHistogramViewSchema = z.object({
    read_at: nullableWireTimestampSchema,
    start_time: wireTimestampSchema,
    bucket_seconds: z.int().positive(),
    bucket_count: z.int().nonnegative(),
    error_count: z.array(z.int().nonnegative()).default([]),
    warn_count: z.array(z.int().nonnegative()).default([]),
    info_count: z.array(z.int().nonnegative()).default([]),
    debug_count: z.array(z.int().nonnegative()).default([]),
    other_count: z.array(z.int().nonnegative()).default([]),
});

export type LogsHistogramView = z.infer<typeof logsHistogramViewSchema>;
