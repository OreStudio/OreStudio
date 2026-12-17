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

import type { FastifyInstance, FastifyRequest } from 'fastify';
import { z } from 'zod';
import {
    busViewSchema,
    fromWireTimestamp,
    SERIES_RANGES,
    gridSeriesViewSchema,
    gridStatsRequestSchema,
    gridUsageViewSchema,
    gridViewSchema,
    isWireTimestamp,
    listTenantsPage,
    readGridUsage,
    readTenantTypes,
    TEST_TENANT_TYPE,
    logsHistogramViewSchema,
    logsViewSchema,
    serviceRosterRequestSchema,
    serviceRosterViewSchema,
    serviceCatalogueRequestSchema,
    serviceCatalogueViewSchema,
    serviceDetailsViewSchema,
    toWireTimestamp,
    type BusView,
    type SeriesRange,
    type WireTimestamp,
} from '@ores/wire-protocol';
import { requireDeploymentRead } from './deployment-access.js';
import { invalidRequest } from './errors.js';
import type { LiveSession } from './sessions.js';

/** One group of the usage view, before its share is known. */
interface UsageRow {
    readonly key: string;
    readonly name: string | null;
    readonly batches: number;
    readonly workunits: number;
    readonly results: number;
    readonly results_unsent: number;
    readonly results_in_progress: number;
    readonly results_done: number;
    readonly outcomes_success: number;
    readonly outcomes_failed: number;
    readonly oldest_unsent_seconds: number;
    readonly unavailable: boolean;
}

const sumOf = (column: readonly number[]): number => column.reduce((sum, count) => sum + count, 0);

/**
 * The usage of the session's own tenant, one group for each party, with the
 * parties' names. A name is a convenience, so a failure to read one is not a
 * failure to read the usage: the group goes out unnamed and the screen shows its id.
 */
async function usageByParty(
    session: LiveSession,
    onNamesFailure: (error: unknown) => void,
): Promise<readonly UsageRow[]> {
    const usage = await readGridUsage(session.client);
    let names: ReadonlyMap<string, string> = new Map();
    if (usage.keys.some((key) => key !== '')) {
        try {
            const parties = await session.client.listParties();
            names = new Map(
                parties.map((party) => [party.id, party.full_name || party.short_code]),
            );
        } catch (error) {
            onNamesFailure(error);
            names = new Map();
        }
    }
    return usage.keys.map((key, i) => ({
        key,
        name: names.get(key) ?? null,
        batches: usage.batches[i] ?? 0,
        workunits: usage.workunits[i] ?? 0,
        results: usage.results[i] ?? 0,
        results_unsent: usage.results_unsent[i] ?? 0,
        results_in_progress: usage.results_in_progress[i] ?? 0,
        results_done: usage.results_done[i] ?? 0,
        outcomes_success: usage.outcomes_success[i] ?? 0,
        outcomes_failed: usage.outcomes_failed[i] ?? 0,
        oldest_unsent_seconds: usage.oldest_unsent_seconds[i] ?? 0,
        unavailable: false,
    }));
}

/**
 * The usage of every tenant, one group for each tenant.
 *
 * Work belongs to the tenant that owns it, and no policy lets the system tenant
 * read another tenant's rows. The operator therefore enters each tenant and
 * reads its usage there, as for any other read of a tenant's own data. Each
 * entry is recorded by the server. A tenant that cannot be entered or read is
 * listed as unavailable and not as empty, so a failure never reads as a tenant
 * that runs nothing. Test infrastructure tenants are left out, as the roster
 * leaves them out.
 */
async function usageByTenant(
    session: LiveSession,
    onFailure: (tenant: string, error: unknown) => void,
    onTruncated: (listed: number, total: number) => void,
): Promise<readonly UsageRow[]> {
    const types = (await readTenantTypes(session.client))
        .map((type) => type.code)
        .filter((code) => code !== TEST_TENANT_TYPE);
    const { tenants, totalCount } = await listTenantsPage(session.client, { types, limit: 1000 });
    if (totalCount > tenants.length) {
        onTruncated(tenants.length, totalCount);
    }
    const rows: UsageRow[] = [];
    for (const tenant of tenants) {
        const name = tenant.name === '' ? tenant.code : tenant.name;
        try {
            const usage =
                tenant.id === session.tenantId
                    ? await readGridUsage(session.client)
                    : await session.client.readInsideTenant(tenant.id, (caller) =>
                          readGridUsage(caller),
                      );
            rows.push({
                key: tenant.id,
                name,
                batches: sumOf(usage.batches),
                workunits: sumOf(usage.workunits),
                results: sumOf(usage.results),
                results_unsent: sumOf(usage.results_unsent),
                results_in_progress: sumOf(usage.results_in_progress),
                results_done: sumOf(usage.results_done),
                outcomes_success: sumOf(usage.outcomes_success),
                outcomes_failed: sumOf(usage.outcomes_failed),
                oldest_unsent_seconds: Math.max(0, ...usage.oldest_unsent_seconds),
                unavailable: false,
            });
        } catch (error) {
            onFailure(tenant.code, error);
            rows.push({
                key: tenant.id,
                name,
                batches: 0,
                workunits: 0,
                results: 0,
                results_unsent: 0,
                results_in_progress: 0,
                results_done: 0,
                outcomes_success: 0,
                outcomes_failed: 0,
                oldest_unsent_seconds: 0,
                unavailable: true,
            });
        }
    }
    return rows;
}

/**
 * The one service whose instances run on the grid's nodes.
 *
 * The wire name is the protocol's, from the service registry; the screen calls
 * the agent a runner, because it is the compute service's process on a machine
 * rather than a wrapper around anything.
 *
 * Named here rather than shared with the services screen: that screen leaves
 * the runners out and this one keeps only them, so each states its own reach
 * into the roster rather than one screen's constant deciding both.
 */
const COMPUTE_RUNNER = 'ores.compute.wrapper';

/**
 * The range presets the bus screen offers, and the window each names.
 *
 * The window is computed here rather than in the browser, because the
 * deployment's clock is the one the samples were stamped against. Every
 * window is open at its end: the read answers a sample at or after the start
 * and before the end, so a window that shares a boundary with the next does
 * not double-count the sample on it.
 */
export const BUS_RANGES = ['15m', '1h', '6h'] as const;
export type BusRange = (typeof BUS_RANGES)[number];

const RANGE_SECONDS: Readonly<Record<BusRange, number>> = {
    '15m': 15 * 60,
    '1h': 60 * 60,
    '6h': 6 * 60 * 60,
};

/**
 * The five JetStream streams this installation creates, by their suffix.
 *
 * The names are the deployment's own, from
 * doc/knowledge/architecture/jetstream_streams_and_consumers.org. They are
 * declared rather than read, because no operation lists the streams that
 * exist; the screen states that gap.
 */
export const BUS_STREAM_SUFFIXES = [
    'marketdata_ticks',
    'synthetic_ticks',
    'synthetic_sandbox_ticks',
    'workflow',
    'compute_assignments',
] as const;

/**
 * The full name of every stream the installation creates, for one broker.
 *
 * A JetStream stream name is the broker's subject prefix with its dots turned
 * into underscores, then the logical suffix, matching the C++ client's
 * `make_stream_name`.
 */
export function busStreamNames(subjectPrefix: string): readonly string[] {
    const prefix = subjectPrefix.replaceAll('.', '_');
    return BUS_STREAM_SUFFIXES.map((suffix) => `${prefix}_${suffix}`);
}

/** The window one range preset names, as the wire timestamps the reads take. */
export function busWindow(
    range: BusRange,
    now: number,
): { readonly start: WireTimestamp; readonly end: WireTimestamp } {
    return {
        start: toWireTimestamp(new Date(now - RANGE_SECONDS[range] * 1000)),
        end: toWireTimestamp(new Date(now)),
    };
}

/** The one field the bus read takes: the range the person chose. */
const busRequestSchema = z.object({ range: z.enum(BUS_RANGES) }).strict();

/**
 * The range presets the grid series offers, and the window and bucket each one reads at.
 *
 * The bucket width is chosen here, not by the browser, so a range always comes
 * back as a few hundred buckets and never as raw rows. An hour reads at a
 * minute, a day at five minutes and a week at half an hour: 60, 288 and 336
 * buckets. The window is computed from the deployment's clock for the same
 * reason the bus window is, and its end is exclusive.
 */
const SERIES_PRESETS: Readonly<
    Record<SeriesRange, { readonly seconds: number; readonly bucketSeconds: number }>
> = {
    '1h': { seconds: 60 * 60, bucketSeconds: 60 },
    '24h': { seconds: 24 * 60 * 60, bucketSeconds: 5 * 60 },
    '7d': { seconds: 7 * 24 * 60 * 60, bucketSeconds: 30 * 60 },
};

/** The window and the bucket width one series range names. */
export function seriesWindow(
    range: SeriesRange,
    now: number,
): {
    readonly start: WireTimestamp;
    readonly end: WireTimestamp;
    readonly bucketSeconds: number;
} {
    const preset = SERIES_PRESETS[range];
    return {
        start: toWireTimestamp(new Date(now - preset.seconds * 1000)),
        end: toWireTimestamp(new Date(now)),
        bucketSeconds: preset.bucketSeconds,
    };
}

/** The one field the series read takes: the range the person chose. */
const gridSeriesRequestSchema = z.object({ range: z.enum(SERIES_RANGES) }).strict();

/**
 * The range presets the logs screen offers, and the window each names.
 *
 * The window is computed here for the same reason the bus window is: the
 * deployment's clock is the one the entries were stamped against, and the
 * read's start is inclusive and its end exclusive, so adjacent windows tile
 * without a line landing in two of them.
 */
export const LOG_RANGES = ['15m', '1h', '6h', '24h'] as const;
export type LogRange = (typeof LOG_RANGES)[number];

const LOG_RANGE_SECONDS: Readonly<Record<LogRange, number>> = {
    '15m': 15 * 60,
    '1h': 60 * 60,
    '6h': 6 * 60 * 60,
    '24h': 24 * 60 * 60,
};

/**
 * The bucket width each range is charted at, so a chart reads a few dozen bars
 * rather than one per entry. Every width divides its range into twelve to
 * twenty-four buckets.
 */
const LOG_RANGE_BUCKET_SECONDS: Readonly<Record<LogRange, number>> = {
    '15m': 60,
    '1h': 5 * 60,
    '6h': 15 * 60,
    '24h': 60 * 60,
};

/** The bucket width one logs range is charted at. */
export function logBucketSeconds(range: LogRange): number {
    return LOG_RANGE_BUCKET_SECONDS[range];
}

/**
 * The severity words the read matches, and the screen offers.
 *
 * They are the store's own words, lower case, as the telemetry sink writes
 * them and the ORE engine parser maps them. The prototype offered them in
 * upper case, which the read's equality filter could never match.
 */
export const LOG_LEVELS = ['error', 'warn', 'info', 'debug'] as const;
export type LogLevel = (typeof LOG_LEVELS)[number];

/** The window one logs range names, as the wire timestamps the read takes. */
export function logWindow(
    range: LogRange,
    now: number,
): { readonly start: WireTimestamp; readonly end: WireTimestamp } {
    return {
        start: toWireTimestamp(new Date(now - LOG_RANGE_SECONDS[range] * 1000)),
        end: toWireTimestamp(new Date(now)),
    };
}

/**
 * The filters the logs reads take, combining with AND as the query does.
 *
 * The source accepts `server` alone. The store stamps every ingested entry
 * `source=server`, nothing publishes a client entry, and the journey says the
 * screen must not offer a filter value that can never match; the wire's
 * `client` value is therefore refused at this boundary rather than answered
 * with an empty page forever. A client publisher would widen this schema with
 * the screen's source list.
 *
 * A service arrives as the name the store stamps on an entry, repeated or
 * comma-separated, because the screen asks for one or more of them at once.
 */
const logsFilterShape = {
    range: z.enum(LOG_RANGES),
    level: z.enum(LOG_LEVELS).optional(),
    source: z.literal('server').optional(),
    service: z.union([z.string(), z.array(z.string())]).optional(),
    component: z.string().min(1).optional(),
    tag: z.string().min(1).optional(),
    message: z.string().min(1).optional(),
};

const logsRequestSchema = z
    .object({
        ...logsFilterShape,
        start: z.custom<WireTimestamp>(isWireTimestamp).optional(),
        end: z.custom<WireTimestamp>(isWireTimestamp).optional(),
        offset: z.coerce.number().pipe(z.int().min(0)).default(0),
        limit: z.coerce.number().pipe(z.int().min(1).max(500)).default(100),
    })
    .strict()
    .refine((value) => (value.start === undefined) === (value.end === undefined), {
        message: 'A drilled window states both instants.',
    });

/** The filters the histogram read takes: the list's, without the page. */
const logsHistogramQuerySchema = z.object(logsFilterShape).strict();

/** The service names a read asked for, from a repeated or comma-separated parameter. */
export function serviceNamesOf(service: string | readonly string[] | undefined): readonly string[] {
    if (service === undefined) {
        return [];
    }
    const parts = typeof service === 'string' ? [service] : service;
    const names = [
        ...new Set(
            parts
                .flatMap((part) => part.split(','))
                .map((name) => name.trim())
                .filter((name) => name !== ''),
        ),
    ];
    if (names.length > 50) {
        throw invalidRequest('A read filters by at most fifty services.');
    }
    if (names.some((name) => name.length > 255)) {
        throw invalidRequest('A service name is at most 255 characters.');
    }
    return names;
}

/**
 * The window a logs read covers: the two instants the person drilled into, or
 * the range preset's window when they have not drilled.
 *
 * A drilled window is bounded by the widest preset, so a click on the chart
 * narrows the read and never widens it past what the screen offers.
 */
export function logsWindow(
    range: LogRange,
    now: number,
    drill: { readonly start: WireTimestamp; readonly end: WireTimestamp } | undefined,
): { readonly start: WireTimestamp; readonly end: WireTimestamp } {
    if (drill === undefined) {
        return logWindow(range, now);
    }
    const length =
        fromWireTimestamp(drill.end).getTime() - fromWireTimestamp(drill.start).getTime();
    if (length <= 0 || length > LOG_RANGE_SECONDS['24h'] * 1000) {
        throw invalidRequest('A drilled window ends after it starts, within a day.');
    }
    return drill;
}

/**
 * The operations routes: what the installation is doing, as the screens read
 * it.
 *
 * The services screen is the first of the four installation screens, so this
 * route is the pattern the grid, bus and logs screens copy: the session, then
 * the request, then one call on the session's own client, then the answer
 * parsed into the shape the browser consumes.
 */

/**
 * The seconds since one instance last reported, or nothing when it never did.
 *
 * The roster read states the report time at any age; the screen states how long
 * ago. The subtraction happens here rather than in the browser, because the
 * deployment's clock is the one the sample was stamped against, and a browser
 * subtracting from its own would state an age the deployment never measured.
 */
export function secondsSinceReport(sampledAt: string | null, now: number): number | null {
    if (sampledAt === null || !isWireTimestamp(sampledAt)) {
        return null;
    }
    return Math.max(0, Math.floor((now - fromWireTimestamp(sampledAt).getTime()) / 1000));
}

export function registerOperationsRoutes(
    server: FastifyInstance,
    requireSession: (request: FastifyRequest) => LiveSession,
    streamPrefix: string,
): void {
    /**
     * The services roster: every expected instance, with the age of its last
     * report.
     *
     * The read belongs to the context that acts on the deployment. The
     * operations area rides the system-administration menu alone, and a web
     * route is not gated by its menu entry, so this is where that reachability
     * is made true. The roster operation checks `telemetry::samples:read` of
     * its own on the server; the mode is what says the caller is reading the
     * deployment rather than a tenant's corner of it.
     */
    server.get('/api/operations/services', async (request) => {
        const session = requireSession(request);
        await requireDeploymentRead(session, 'The services of a deployment');
        /*
         * The read takes no fields, and the request schema is strict, so a
         * query that names one is refused at the boundary rather than stripped
         * and then answered.
         */
        if (!serviceRosterRequestSchema.safeParse(request.query ?? {}).success) {
            throw invalidRequest('The services read takes no query fields.');
        }
        const now = Date.now();
        const slots = await session.client.serviceRoster();
        return serviceRosterViewSchema.parse({
            rows: slots.map((slot) => ({
                ...slot,
                age_seconds: secondsSinceReport(slot.sampled_at, now),
            })),
        });
    });

    /**
     * One catalogue entry, with the rows the registry states for it.
     *
     * The catalogue belongs to the deployment, and the read serves all of it.
     * The request names one service and nothing else, so a query that carries
     * another field is refused at the boundary rather than stripped. A name the
     * catalogue does not carry answers with no service, which is the screen's
     * fact and not an error.
     */
    server.get('/api/operations/services/details', async (request) => {
        const session = requireSession(request);
        await requireDeploymentRead(session, 'The catalogue of a deployment');
        const query = (request.query ?? {}) as Record<string, unknown>;
        if (
            typeof query['service'] !== 'string' ||
            query['service'] === '' ||
            Object.keys(query).some((key) => key !== 'service')
        ) {
            throw invalidRequest(
                'The catalogue read names the service it reads, and nothing else.',
            );
        }
        const service = await session.client.serviceDetails(query['service']);
        return serviceDetailsViewSchema.parse({ service });
    });

    /**
     * Every catalogue entry, enabled or not, ordered by the name a person reads.
     *
     * The list is the screen's way in: it opens on the entries rather than on a
     * name the caller already knows. The read takes no fields, and the request
     * schema is strict, so a query that names one is refused at the boundary.
     */
    server.get('/api/operations/services/catalogue', async (request) => {
        const session = requireSession(request);
        await requireDeploymentRead(session, 'The catalogue of a deployment');
        if (!serviceCatalogueRequestSchema.safeParse(request.query ?? {}).success) {
            throw invalidRequest('The catalogue list read takes no query fields.');
        }
        const services = await session.client.serviceCatalogue();
        return serviceCatalogueViewSchema.parse({ services });
    });

    /**
     * The compute grid: the stored summary and the nodes, each with its runner.
     *
     * The grid belongs to the installation, and the node read serves all of it;
     * the stored counters are narrower, computed by the poller for one tenant,
     * so the view carries them as they are and the screen says whose they are.
     * The names a person reads arrive from the host registry, and the runner
     * heartbeat carries the same host id as the node sample, so the agent
     * fields are folded onto the node it runs on rather than listed in a second
     * table. A node whose runner never reported keeps its row with the missing
     * state.
     */
    server.get('/api/operations/grid', async (request) => {
        const session = requireSession(request);
        await requireDeploymentRead(session, 'The grid of a deployment');
        if (!gridStatsRequestSchema.safeParse(request.query ?? {}).success) {
            throw invalidRequest('The grid read takes no query fields.');
        }
        const stats = await session.client.gridStats();
        const hosts = await session.client.listHosts();
        const slots = await session.client.serviceRoster();
        const hostNames = new Map(
            hosts.map((host) => [host.id, host.display_name || host.external_id]),
        );
        const nameOf = (hostId: string | null): string | null =>
            hostId === null ? null : (hostNames.get(hostId) ?? null);
        // The host row holds what the computer reported about its hardware.
        const hardware = new Map(
            hosts.map((host) => [host.id, { cpu_count: host.cpu_count, ram_mb: host.ram_mb }]),
        );
        const runnersByHost = new Map<string, (typeof slots)[number]>();
        for (const slot of slots) {
            if (slot.service_name === COMPUTE_RUNNER && slot.host_id !== null) {
                runnersByHost.set(slot.host_id, slot);
            }
        }
        return gridViewSchema.parse({
            sampled_at: stats.sampled_at === '' ? null : stats.sampled_at,
            total_hosts: stats.total_hosts,
            online_hosts: stats.online_hosts,
            idle_hosts: stats.idle_hosts,
            total_workunits: stats.total_workunits,
            total_batches: stats.total_batches,
            active_batches: stats.active_batches,
            outcomes_success: stats.outcomes_success,
            outcomes_client_error: stats.outcomes_client_error,
            outcomes_no_reply: stats.outcomes_no_reply,
            nodes: stats.node_summaries.map((node) => {
                const runner = runnersByHost.get(node.host_id);
                return {
                    ...node,
                    host: nameOf(node.host_id),
                    cpu_count: hardware.get(node.host_id)?.cpu_count ?? 0,
                    ram_mb: hardware.get(node.host_id)?.ram_mb ?? 0,
                    instance_id: runner?.instance_id ?? null,
                    state: runner?.state ?? 'missing',
                    version: runner?.version ?? null,
                };
            }),
        });
    });

    /**
     * The grid's samples over a range, as the load and node panels read them.
     *
     * One call carries both series on one time axis: the grid counters per
     * bucket, and one row of buckets per node. The window and the bucket come
     * from the preset and the deployment's clock, the two reads run together,
     * and the host registry is joined onto the nodes so a node carries the name
     * a person reads, or none when no host names it. A cell with no sample keeps
     * its place and says so through the samples column, so the browser never
     * reads a gap as a measured zero.
     */
    server.get('/api/operations/grid/series', async (request) => {
        const session = requireSession(request);
        // An operator reads the whole grid. A tenant's session, or a party's, reads the
        // series of its own work: the compute service counts the rows the session may see,
        // and the fleet counts are the installation's capacity with no machine named.
        const operator = session.mode === 'system-administration';
        if (operator) {
            await requireDeploymentRead(session, 'The grid series of a deployment');
        }
        const parsed = gridSeriesRequestSchema.safeParse(request.query ?? {});
        if (!parsed.success) {
            throw invalidRequest('The grid series read takes a range of 1h, 24h or 7d.');
        }
        const now = Date.now();
        const window = seriesWindow(parsed.data.range, now);
        const input = {
            startTime: window.start,
            endTime: window.end,
            bucketSeconds: window.bucketSeconds,
        };
        // The nodes and hosts are the installation's machines, so a tenant is not shown them.
        const [grid, nodes, hosts] = operator
            ? await Promise.all([
                  session.client.gridSeries(input),
                  session.client.nodeSeries(input),
                  session.client.listHosts(),
              ])
            : [await session.client.gridSeries(input), undefined, []];
        const hostNames = new Map(
            hosts.map((host) => [host.id, host.display_name || host.external_id]),
        );
        return gridSeriesViewSchema.parse({
            read_at: toWireTimestamp(new Date(now)),
            range: parsed.data.range,
            start_time: grid.start_time,
            bucket_seconds: grid.bucket_seconds,
            bucket_count: grid.bucket_count,
            grid,
            nodes:
                nodes === undefined
                    ? { list: [] }
                    : {
                          ...nodes,
                          list: nodes.nodes.map((node) => ({
                              ...node,
                              host: hostNames.get(node.host_id) ?? null,
                          })),
                      },
        });
    });

    /**
     * Who uses the grid: one group for each tenant for an operator in system
     * administration, and one group for each party for a tenant's session.
     *
     * The route states no scope. The compute service counts one tenant, the one
     * the call is made inside, and groups it by party. An operator reads each
     * tenant by entering it, because no policy lets the system tenant read
     * another tenant's work. Each group carries its share of the results.
     */
    server.get('/api/operations/grid/usage', async (request) => {
        const session = requireSession(request);
        if (Object.keys((request.query as object | undefined) ?? {}).length > 0) {
            throw invalidRequest('The grid usage read takes no query fields.');
        }
        const byTenant = session.mode === 'system-administration';
        if (byTenant) {
            await requireDeploymentRead(session, 'The grid usage of a deployment');
        }
        const rows = byTenant
            ? await usageByTenant(
                  session,
                  (tenant, error) =>
                      request.log.warn(
                          { err: error, tenant },
                          'The usage of a tenant was not read.',
                      ),
                  (listed, total) =>
                      request.log.warn(
                          { listed, total },
                          'The usage lists the first tenants only; the roster holds more.',
                      ),
              )
            : await usageByParty(session, (error) =>
                  request.log.debug({ err: error }, 'The names of the parties were not read.'),
              );
        const total = rows.reduce((sum, row) => sum + row.results, 0);
        return gridUsageViewSchema.parse({
            read_at: toWireTimestamp(new Date()),
            group_kind: byTenant ? 'tenant' : 'party',
            groups: rows.map((row) => ({
                ...row,
                share: total === 0 ? 0 : row.results / total,
            })),
        });
    });

    /**
     * The message bus: the NATS server samples over a range, and one row per
     * stream.
     *
     * The window is derived from the deployment's clock, so the browser never
     * states a time the deployment did not measure, and it is start-inclusive
     * and end-exclusive so adjacent windows tile. The server samples travel
     * whole, newest first, because the vitals and the movement across the range
     * are two readings of the same series and the counters are running totals
     * that only a subtraction over the range turns into movement.
     *
     * The stream rows come from one read per stream. The streams are named here
     * rather than discovered, because no operation lists the streams that exist
     * or have samples; the screen states that gap. A stream with no sample in
     * the range contributes no row rather than a row of zeros.
     */
    server.get('/api/operations/bus', async (request) => {
        const session = requireSession(request);
        await requireDeploymentRead(session, 'The message bus of a deployment');
        const parsed = busRequestSchema.safeParse(request.query ?? {});
        if (!parsed.success) {
            throw invalidRequest('The message bus read takes a range of 15m, 1h or 6h.');
        }
        const window = busWindow(parsed.data.range, Date.now());
        const samples = await session.client.natsServerSamples({
            startTime: window.start,
            endTime: window.end,
        });
        const streams = [];
        for (const streamName of busStreamNames(streamPrefix)) {
            const rows = await session.client.natsStreamSamples({
                streamName,
                startTime: window.start,
                endTime: window.end,
            });
            const newest = rows[0];
            if (newest !== undefined) {
                streams.push(newest);
            }
        }
        return busViewSchema.parse({
            sampled_at: samples[0]?.sampled_at ?? null,
            samples,
            streams,
        });
    });

    /**
     * The telemetry logs: one page of the entries a filter selects, and the
     * count of everything it matches.
     *
     * The filters combine with AND, which is the query's own rule: one call
     * carries all of them, and the read does the narrowing. The window is
     * derived from the deployment's clock and is start-inclusive and
     * end-exclusive, so adjacent windows tile. The limit and the offset are
     * the page the person asked for, and the total is what says whether the
     * filter is narrow enough to read.
     *
     * `source=client` is refused rather than forwarded, because the store
     * cannot hold a client entry today and a filter that can never match must
     * not be offered. The read's own enum still supports it, so a client
     * publisher widens this route with the screen.
     */
    server.get('/api/operations/logs', async (request) => {
        const session = requireSession(request);
        await requireDeploymentRead(session, 'The telemetry logs of a deployment');
        const parsed = logsRequestSchema.safeParse(request.query ?? {});
        if (!parsed.success) {
            throw invalidRequest(
                'The logs read takes a range, the filters the journey names, and a page.',
            );
        }
        const {
            range,
            level,
            source,
            service,
            start,
            end,
            component,
            tag,
            message,
            offset,
            limit,
        } = parsed.data;
        const now = Date.now();
        const window = logsWindow(
            range,
            now,
            start !== undefined && end !== undefined ? { start, end } : undefined,
        );
        const page = await session.client.listLogs({
            startTime: window.start,
            endTime: window.end,
            level: level ?? null,
            source: source ?? null,
            sourceNames: serviceNamesOf(service),
            component: component ?? null,
            tag: tag ?? null,
            messageContains: message ?? null,
            offset,
            limit,
        });
        return logsViewSchema.parse({
            read_at: toWireTimestamp(new Date(now)),
            entries: page.entries,
            total: page.totalCount,
            limit,
            offset,
        });
    });

    /**
     * The same filter as the log list, counted per time bucket and level.
     *
     * The count happens in the telemetry service, so the screen draws the whole
     * range without pulling a row and without reading the pages the person has
     * not opened. The bucket width is the screen's, chosen so the range lands
     * between twelve and twenty-four bars, and the window is the range preset's:
     * a chart keeps the range while the table drills into a bucket of it.
     */
    server.get('/api/operations/logs/histogram', async (request) => {
        const session = requireSession(request);
        await requireDeploymentRead(session, 'The telemetry logs of a deployment');
        const parsed = logsHistogramQuerySchema.safeParse(request.query ?? {});
        if (!parsed.success) {
            throw invalidRequest(
                'The histogram read takes a range and the filters the journey names.',
            );
        }
        const { range, level, source, service, component, tag, message } = parsed.data;
        const now = Date.now();
        const window = logWindow(range, now);
        const histogram = await session.client.logHistogram({
            startTime: window.start,
            endTime: window.end,
            bucketSeconds: logBucketSeconds(range),
            source: source ?? null,
            sourceNames: serviceNamesOf(service),
            level: level ?? null,
            component: component ?? null,
            tag: tag ?? null,
            messageContains: message ?? null,
        });
        return logsHistogramViewSchema.parse({
            read_at: toWireTimestamp(new Date(now)),
            start_time: histogram.startTime,
            bucket_seconds: histogram.bucketSeconds,
            bucket_count: histogram.bucketCount,
            error_count: histogram.errorCount,
            warn_count: histogram.warnCount,
            info_count: histogram.infoCount,
            debug_count: histogram.debugCount,
            other_count: histogram.otherCount,
        });
    });
}
