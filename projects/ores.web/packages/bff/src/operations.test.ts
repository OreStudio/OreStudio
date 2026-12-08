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

import { dirname, resolve } from 'node:path';
import { fileURLToPath } from 'node:url';
import { describe, expect, it } from 'vitest';
import {
    fromWireTimestamp,
    toWireTimestamp,
    type OresClient,
    type SessionMode,
} from '@ores/wire-protocol';
import type { Config } from './config.js';
import { MY_ROLES_SUBJECT, myRolesAnswer } from './deployment-roles.testing.js';
import {
    busStreamNames,
    busWindow,
    logBucketSeconds,
    logWindow,
    secondsSinceReport,
} from './operations.js';
import { resolveBroker } from './broker.js';
import { buildServer, sessionCookieName } from './server.js';
import { createSessionStore } from './sessions.js';
import { loadSiteConfiguration, SITE_CONFIG_VARIABLE } from './site-config.js';

/**
 * The operations routes: the services roster, and who may read it.
 *
 * What is checked is what the BFF decides: that it asks the session's client
 * once for the roster, that it marks each row's age from the deployment's
 * clock, and that a session which does not act on the deployment is refused
 * before any call goes out.
 */

const config: Config = {
    port: 0,
    host: '127.0.0.1',
    logLevel: 'silent',
    session: { ttlSeconds: 3600, cookieSecure: false },
    allowedOrigins: [],
    loginAttemptsPerMinute: 100,
};

/** The environment this file's site configuration serves. */
const ENVIRONMENT_ID = 'eager_maxwell';
const SESSION_COOKIE = sessionCookieName(ENVIRONMENT_ID);

function siteConfiguration(): ReturnType<typeof loadSiteConfiguration> {
    const path = resolve(
        dirname(fileURLToPath(import.meta.url)),
        '../../../config/environments.json',
    );
    return loadSiteConfiguration({
        environment: { [SITE_CONFIG_VARIABLE]: path },
        environmentId: ENVIRONMENT_ID,
    });
}

const SYSTEM_TENANT = 'ffffffff-ffff-4fff-8fff-ffffffffffff';
const ACCOUNT = '11111111-1111-4111-8111-111111111111';
const INSTANCE = '91b0f33d-4b32-4f65-8809-2d3e4f506172';

/** One roster slot as the read answers it. */
function wireSlot(overrides: Record<string, unknown> = {}): Record<string, unknown> {
    return {
        service_name: 'ores.iam.service',
        display_name: 'IAM Service',
        description: '',
        service_account: null,
        slot: 1,
        state: 'running',
        instance_id: INSTANCE,
        host_id: null,
        version: 'v0.0.25',
        sampled_at: toWireTimestamp(new Date(Date.now() - 5_000)),
        ...overrides,
    };
}

const HOST = '3c7b12d5-6d54-4b87-8a2b-4f5061728394';
const UNKNOWN_HOST = 'ad55e110-0000-4000-8000-000000000099';

/** One host as the registry answers it. */
function wireHost(overrides: Record<string, unknown> = {}): Record<string, unknown> {
    return {
        version: 1,
        tenant_id: SYSTEM_TENANT,
        id: HOST,
        external_id: 'grid-01.example.com',
        display_name: 'Grid 01',
        location: 'ldn',
        cpu_count: 8,
        ram_mb: 32768,
        gpu_type: '',
        credit_total: 100,
        modified_by: 'sysadmin',
        performed_by: 'sysadmin',
        change_reason_code: 'new',
        change_commentary: '',
        recorded_at: '2026-10-04T14:31:02Z',
        ...overrides,
    };
}

/** The grid reply: the stored counters and the newest sample of every node. */
function wireGridStats(overrides: Record<string, unknown> = {}): Record<string, unknown> {
    return {
        success: true,
        message: '',
        total_hosts: 2,
        online_hosts: 1,
        idle_hosts: 0,
        total_workunits: 3,
        total_batches: 1,
        active_batches: 1,
        outcomes_success: 4,
        outcomes_client_error: 1,
        outcomes_no_reply: 0,
        sampled_at: '2026-10-04T14:31:02Z',
        node_summaries: [
            {
                host_id: HOST,
                tasks_completed: 1284,
                tasks_failed: 2,
                tasks_since_last: 12,
                avg_task_duration_ms: 42_000,
                max_task_duration_ms: 51_000,
                input_bytes_fetched: 1_288_490_188,
                output_bytes_uploaded: 230_686_720,
                seconds_since_hb: 8,
            },
            {
                host_id: UNKNOWN_HOST,
                tasks_completed: 57,
                tasks_failed: 0,
                tasks_since_last: 2,
                avg_task_duration_ms: 51_000,
                max_task_duration_ms: 60_000,
                input_bytes_fetched: 18_874_368,
                output_bytes_uploaded: 3_145_728,
                seconds_since_hb: 31,
            },
        ],
        ...overrides,
    };
}

const ACME_TENANT_ID = '44444444-4444-4444-4444-444444444444';
const BARCLAYS_TENANT_ID = '55555555-5555-5555-5555-555555555555';

const TENANT_TYPES = {
    types: [
        { type: 'production', name: 'Production', display_order: 1 },
        { type: 'automation', name: 'Automation', display_order: 2 },
        { type: 'system', name: 'System', display_order: 3 },
    ],
};

/** One tenant as the registry writes it. */
function wireUsageTenant(id: string, code: string, name: string): Record<string, unknown> {
    return {
        version: 1,
        tenant_id: SYSTEM_TENANT,
        id,
        code,
        name,
        type: 'production',
        description: '',
        hostname: code,
        status: 'active',
        is_registration_default: false,
        modified_by: 'system',
        performed_by: 'system',
        change_reason_code: 'new',
        change_commentary: '',
        recorded_at: '2026-10-01T09:00:00Z',
    };
}

/** A grid usage reply as the wire answers it: two groups, the second with no party. */
function wireGridUsage(overrides: Record<string, unknown> = {}): Record<string, unknown> {
    return {
        success: true,
        message: '',
        group_kind: 'party',
        keys: ['aaaaaaaa-aaaa-4aaa-8aaa-aaaaaaaaaaaa', ''],
        batches: [2, 1],
        workunits: [30, 10],
        results: [30, 10],
        results_unsent: [5, 0],
        results_in_progress: [5, 0],
        results_done: [20, 10],
        outcomes_success: [18, 10],
        outcomes_failed: [2, 0],
        oldest_unsent_seconds: [90, 0],
        ...overrides,
    };
}

/** A grid series reply as the wire answers it: 3 buckets, the middle one a gap. */
function wireGridSeries(overrides: Record<string, unknown> = {}): Record<string, unknown> {
    return {
        success: true,
        message: '',
        start_time: '2026-10-04T13:00:00Z',
        bucket_seconds: 60,
        bucket_count: 3,
        samples: [2, 0, 1],
        total_hosts: [2, 0, 2],
        online_hosts: [2, 0, 1],
        idle_hosts: [0, 0, 1],
        results_inactive: [0, 0, 0],
        results_unsent: [4, 0, 1],
        results_in_progress: [2, 0, 1],
        results_done: [10, 0, 16],
        total_workunits: [16, 0, 18],
        total_batches: [1, 0, 1],
        active_batches: [1, 0, 1],
        outcomes_success: [10, 0, 15],
        outcomes_client_error: [0, 0, 1],
        outcomes_no_reply: [0, 0, 0],
        ...overrides,
    };
}

/** A node series reply: two nodes, three buckets, row-major. */
function wireNodeSeries(overrides: Record<string, unknown> = {}): Record<string, unknown> {
    return {
        success: true,
        message: '',
        start_time: '2026-10-04T13:00:00Z',
        bucket_seconds: 60,
        bucket_count: 3,
        nodes: [
            { host_id: HOST, machine: 'alpha' },
            { host_id: UNKNOWN_HOST, machine: 'beta' },
        ],
        samples: [2, 0, 1, 0, 1, 0],
        tasks_completed: [5, 0, 9, 0, 4, 0],
        tasks_failed: [1, 0, 2, 0, 0, 0],
        tasks_since_last: [3, 0, 4, 0, 4, 0],
        avg_task_duration_ms: [160, 0, 50, 0, 10, 0],
        max_task_duration_ms: [400, 0, 60, 0, 20, 0],
        input_bytes_fetched: [30, 0, 5, 0, 100, 0],
        output_bytes_uploaded: [3, 0, 5, 0, 200, 0],
        ...overrides,
    };
}

function buildTestServer(
    mode: SessionMode,
    slots: readonly Record<string, unknown>[],
    grid: Record<string, unknown> = wireGridStats(),
    hosts: readonly Record<string, unknown>[] = [wireHost()],
    serverSamples: readonly Record<string, unknown>[] = [],
    streamSamples: readonly Record<string, unknown>[] = [],
    logEntries: readonly Record<string, unknown>[] = [],
    permissionCodes?: readonly string[],
    gridSeries: Record<string, unknown> = wireGridSeries(),
    nodeSeries: Record<string, unknown> = wireNodeSeries(),
    usage: Record<string, unknown> = wireGridUsage(),
    parties: readonly Record<string, unknown>[] = [],
    tenants: readonly Record<string, unknown>[] = [],
    usageByTenant: Readonly<Record<string, Record<string, unknown> | Error>> = {},
    histogram: Record<string, unknown> = wireLogHistogram(),
) {
    const sessions = createSessionStore({ ttlSeconds: 60 });
    const calls: { subject: string; body: unknown }[] = [];
    const client = {
        async callAuthenticated(
            subject: string,
            body: unknown,
            schema: { parse: (value: unknown) => unknown },
        ): Promise<unknown> {
            if (subject === MY_ROLES_SUBJECT) {
                return schema.parse(myRolesAnswer(mode, permissionCodes));
            }
            calls.push({ subject, body });
            if (subject === 'compute.v1.ops.get_grid_usage') {
                return schema.parse(usage);
            }
            if (subject === 'iam.v1.tenant_types.list') {
                return schema.parse(TENANT_TYPES);
            }
            if (subject === 'dq.v1.badge_definitions.list') {
                return schema.parse({});
            }
            if (subject === 'iam.v1.tenants.list') {
                return schema.parse({
                    result: { outcome: 'ok' },
                    tenants,
                    total: tenants.length,
                });
            }
            throw new Error(`unexpected call ${subject}`);
        },
        async readInsideTenant<T>(
            tenantId: string,
            read: (caller: {
                callAuthenticated: (
                    subject: string,
                    body: unknown,
                    schema: { parse: (value: unknown) => unknown },
                ) => Promise<unknown>;
            }) => Promise<T>,
        ): Promise<T> {
            calls.push({ subject: 'enter', body: tenantId });
            try {
                const answer = usageByTenant[tenantId];
                if (answer instanceof Error) {
                    throw answer;
                }
                return await read({
                    callAuthenticated: async (subject, _body, schema) => {
                        calls.push({ subject: `inside ${subject}`, body: tenantId });
                        return schema.parse(
                            answer ??
                                wireGridUsage({
                                    keys: [],
                                    batches: [],
                                    workunits: [],
                                    results: [],
                                    results_unsent: [],
                                    results_in_progress: [],
                                    results_done: [],
                                    outcomes_success: [],
                                    outcomes_failed: [],
                                }),
                        );
                    },
                });
            } finally {
                calls.push({ subject: 'leave', body: tenantId });
            }
        },
        async serviceRoster(): Promise<readonly Record<string, unknown>[]> {
            calls.push({ subject: 'telemetry.v1.ops.get_service_roster', body: {} });
            return slots;
        },
        async gridStats(): Promise<Record<string, unknown>> {
            calls.push({ subject: 'compute.v1.ops.get_grid_stats', body: {} });
            return grid;
        },
        async gridSeries(input: Record<string, unknown>): Promise<Record<string, unknown>> {
            calls.push({ subject: 'compute.v1.ops.get_grid_series', body: input });
            return gridSeries;
        },
        async nodeSeries(input: Record<string, unknown>): Promise<Record<string, unknown>> {
            calls.push({ subject: 'compute.v1.ops.get_node_series', body: input });
            return nodeSeries;
        },
        async listParties(): Promise<readonly Record<string, unknown>[]> {
            calls.push({ subject: 'refdata.v1.parties.list', body: {} });
            return parties;
        },
        async listHosts(): Promise<readonly Record<string, unknown>[]> {
            calls.push({ subject: 'compute.v1.hosts.list', body: {} });
            return hosts;
        },
        async natsServerSamples(
            input: Record<string, unknown>,
        ): Promise<readonly Record<string, unknown>[]> {
            calls.push({ subject: 'telemetry.v1.nats_server_samples.list', body: input });
            return serverSamples;
        },
        async natsStreamSamples(input: {
            readonly streamName: string;
        }): Promise<readonly Record<string, unknown>[]> {
            calls.push({ subject: 'telemetry.v1.nats_stream_samples.list', body: input });
            return streamSamples.filter((row) => row['stream_name'] === input.streamName);
        },
        async listLogs(input: { readonly offset?: number; readonly limit?: number }): Promise<{
            readonly entries: readonly Record<string, unknown>[];
            readonly totalCount: number;
        }> {
            calls.push({ subject: 'telemetry.v1.logs.list', body: input });
            const offset = input.offset ?? 0;
            const limit = input.limit ?? 100;
            return {
                entries: logEntries.slice(offset, offset + limit),
                totalCount: logEntries.length,
            };
        },
        async close(): Promise<void> {
            return undefined;
        },
        async logHistogram(input: Record<string, unknown>): Promise<Record<string, unknown>> {
            calls.push({ subject: 'telemetry.v1.logs.histogram', body: input });
            return histogram;
        },
    } as unknown as OresClient;
    const session = sessions.create({
        client,
        session: null,
        username: 'sysadmin',
        email: 'sysadmin@acme.example',
        accountId: ACCOUNT,
        tenantId: SYSTEM_TENANT,
        tenantName: 'System',
        mode,
        version: 'v0.0.25 (test)',
        availableParties: [
            {
                id: SYSTEM_TENANT,
                name: 'System',
                partyCategory: 'Operational',
                businessCenterCode: 'GBLO',
            },
        ],
        accessLifetimeSeconds: 1800,
        passwordResetRequired: false,
        sessionId: '77777777-7777-4777-8777-777777777777',
    });
    const server = buildServer({
        config,
        site: siteConfiguration(),
        sessions,
        createClient: () => ({ client, connect: async () => undefined }),
    });
    return { server, cookies: { [SESSION_COOKIE]: session.id }, calls };
}

describe('the deployment read', () => {
    it('is not granted by everything, even to a session in the system tenant', async () => {
        const { server, cookies, calls } = buildTestServer(
            'system-administration',
            [wireSlot()],
            wireGridStats(),
            [wireHost()],
            [],
            [],
            [],
            ['*'],
        );

        const response = await server.inject({
            method: 'GET',
            url: '/api/operations/services',
            cookies,
        });
        await server.close();

        expect(response.statusCode).toBe(403);
        expect(calls).toEqual([]);
    });

    it('is granted by the installation wildcard', async () => {
        const { server, cookies } = buildTestServer(
            'system-administration',
            [wireSlot()],
            wireGridStats(),
            [wireHost()],
            [],
            [],
            [],
            ['installation::*'],
        );

        const response = await server.inject({
            method: 'GET',
            url: '/api/operations/services',
            cookies,
        });
        await server.close();

        expect(response.statusCode).toBe(200);
    });
});

describe('GET /api/operations/services', () => {
    it('answers the roster with each row dated from the deployment clock', async () => {
        const { server, cookies, calls } = buildTestServer('system-administration', [
            wireSlot(),
            wireSlot({
                service_name: 'ores.analytics.service',
                state: 'missing',
                instance_id: null,
                version: null,
                sampled_at: null,
            }),
        ]);

        const response = await server.inject({
            method: 'GET',
            url: '/api/operations/services',
            cookies,
        });
        await server.close();

        expect(response.statusCode).toBe(200);
        const rows = (response.json() as { rows: Record<string, unknown>[] }).rows;
        expect(rows.map((row) => row['service_name'])).toEqual([
            'ores.iam.service',
            'ores.analytics.service',
        ]);
        // The running row is about five seconds old; the missing slot never
        // reported, so it carries no age at all rather than a made-up one.
        expect(typeof rows[0]?.['age_seconds']).toBe('number');
        expect(rows[1]?.['age_seconds']).toBeNull();
        expect(rows[1]?.['sampled_at']).toBeNull();
        // One read, sent with the empty request the roster operation declares.
        expect(calls).toEqual([{ subject: 'telemetry.v1.ops.get_service_roster', body: {} }]);
    });

    it('refuses a query field the read does not take', async () => {
        const { server, cookies, calls } = buildTestServer('system-administration', [wireSlot()]);

        const response = await server.inject({
            method: 'GET',
            url: '/api/operations/services?scope=all',
            cookies,
        });
        await server.close();

        expect(response.statusCode).toBe(400);
        expect(response.json()).toMatchObject({ code: 'invalid-request' });
        // Refused at the boundary: nothing was read from the deployment.
        expect(calls).toEqual([]);
    });

    it('refuses a session that does not act on the deployment', async () => {
        const { server, cookies, calls } = buildTestServer('tenant-administration', [wireSlot()]);

        const response = await server.inject({
            method: 'GET',
            url: '/api/operations/services',
            cookies,
        });
        await server.close();

        expect(response.statusCode).toBe(403);
        expect(response.json()).toMatchObject({ code: 'forbidden' });
        // Refused at the boundary: nothing was read from the deployment.
        expect(calls).toEqual([]);
    });

    it('refuses a caller with no session at all', async () => {
        const { server } = buildTestServer('system-administration', [wireSlot()]);

        const response = await server.inject({ method: 'GET', url: '/api/operations/services' });
        await server.close();

        expect(response.statusCode).toBe(401);
    });
});

/** The grid view as the browser reads it. */
interface GridBody {
    readonly sampled_at: string | null;
    readonly total_hosts: number;
    readonly nodes: readonly {
        readonly host_id: string;
        readonly host: string | null;
        readonly instance_id: string | null;
        readonly state: string;
        readonly version: string | null;
        readonly tasks_failed: number;
        readonly max_task_duration_ms: number;
        readonly cpu_count: number;
        readonly ram_mb: number;
    }[];
}

describe('GET /api/operations/grid/series', () => {
    interface SeriesBody {
        read_at: string;
        range: string;
        start_time: string;
        bucket_seconds: number;
        bucket_count: number;
        grid: Record<string, number[]>;
        nodes: {
            list: { host_id: string; machine: string; host: string | null }[];
            samples: number[];
            tasks_since_last: number[];
        };
    }

    it('answers both series on one axis, with the preset deciding the bucket', async () => {
        const { server, cookies, calls } = buildTestServer('system-administration', []);

        const response = await server.inject({
            method: 'GET',
            url: '/api/operations/grid/series?range=24h',
            cookies,
        });
        await server.close();

        expect(response.statusCode).toBe(200);
        const body = response.json() as SeriesBody;
        expect(body.range).toBe('24h');
        expect(body.start_time).toBe('2026-10-04T13:00:00Z');
        expect(body.bucket_count).toBe(3);
        // The columns travel as the read gave them, with the gap kept in place.
        expect(body.grid['samples']).toEqual([2, 0, 1]);
        expect(body.grid['results_done']).toEqual([10, 0, 16]);
        expect(body.nodes.samples).toEqual([2, 0, 1, 0, 1, 0]);
        expect(body.nodes.tasks_since_last).toEqual([3, 0, 4, 0, 4, 0]);
        // Both reads were asked for the same window and the five-minute bucket
        // the 24 hour preset names, and the host registry was read once.
        const asked = calls.filter((call) => call.subject.includes('series'));
        expect(asked.map((call) => call.subject).sort()).toEqual([
            'compute.v1.ops.get_grid_series',
            'compute.v1.ops.get_node_series',
        ]);
        for (const call of asked) {
            const input = call.body as {
                bucketSeconds: number;
                startTime: string;
                endTime: string;
            };
            expect(input.bucketSeconds).toBe(300);
            const spanMs =
                Date.parse(input.endTime.replace(' ', 'T')) -
                Date.parse(input.startTime.replace(' ', 'T'));
            expect(spanMs).toBe(24 * 60 * 60 * 1000);
        }
        expect(calls.filter((call) => call.subject === 'compute.v1.hosts.list')).toHaveLength(1);
    });

    it('reads each preset at its own bucket width', async () => {
        const widths: Record<string, number> = { '1h': 60, '24h': 300, '7d': 1800 };
        for (const [range, bucketSeconds] of Object.entries(widths)) {
            const { server, cookies, calls } = buildTestServer('system-administration', []);
            const response = await server.inject({
                method: 'GET',
                url: `/api/operations/grid/series?range=${range}`,
                cookies,
            });
            await server.close();
            expect(response.statusCode).toBe(200);
            const call = calls.find((c) => c.subject === 'compute.v1.ops.get_grid_series');
            expect((call?.body as { bucketSeconds: number }).bucketSeconds).toBe(bucketSeconds);
        }
    });

    it('names a node the registry knows and leaves the one it does not unnamed', async () => {
        const { server, cookies } = buildTestServer('system-administration', []);

        const response = await server.inject({
            method: 'GET',
            url: '/api/operations/grid/series?range=1h',
            cookies,
        });
        await server.close();

        const { list } = (response.json() as SeriesBody).nodes;
        expect(list.map((node) => node.host)).toEqual(['Grid 01', null]);
        expect(list.map((node) => node.machine)).toEqual(['alpha', 'beta']);
    });

    it('answers an empty range as empty columns and not as zeros', async () => {
        const { server, cookies } = buildTestServer(
            'system-administration',
            [],
            wireGridStats(),
            [wireHost()],
            [],
            [],
            [],
            undefined,
            wireGridSeries({ samples: [], total_hosts: [], bucket_count: 0 }),
            wireNodeSeries({ nodes: [], samples: [], bucket_count: 0 }),
        );

        const response = await server.inject({
            method: 'GET',
            url: '/api/operations/grid/series?range=1h',
            cookies,
        });
        await server.close();

        const body = response.json() as SeriesBody;
        expect(body.grid['samples']).toEqual([]);
        expect(body.nodes.list).toEqual([]);
    });

    it('serves a tenant its own series and no node of the installation', async () => {
        const { server, cookies, calls } = buildTestServer('tenant', []);

        const response = await server.inject({
            method: 'GET',
            url: '/api/operations/grid/series?range=1h',
            cookies,
        });
        await server.close();

        expect(response.statusCode).toBe(200);
        const body = response.json() as SeriesBody;
        expect(body.grid['results_done']).toEqual([10, 0, 16]);
        // The machines are the installation's, so neither the node series nor the host
        // registry is read for a tenant, and the answer lists no node.
        expect(body.nodes.list).toEqual([]);
        const subjects = calls.map((call) => call.subject);
        expect(subjects).toContain('compute.v1.ops.get_grid_series');
        expect(subjects).not.toContain('compute.v1.ops.get_node_series');
        expect(subjects).not.toContain('compute.v1.hosts.list');
    });

    it('refuses a range that is not a preset, and any other field', async () => {
        for (const url of [
            '/api/operations/grid/series',
            '/api/operations/grid/series?range=30d',
            '/api/operations/grid/series?range=1h&bucket=1',
        ]) {
            const { server, cookies, calls } = buildTestServer('system-administration', []);
            const response = await server.inject({ method: 'GET', url, cookies });
            await server.close();
            expect(response.statusCode).toBe(400);
            expect(calls).toEqual([]);
        }
    });

    it('refuses an anonymous caller', async () => {
        const { server } = buildTestServer('system-administration', []);

        const response = await server.inject({
            method: 'GET',
            url: '/api/operations/grid/series?range=1h',
        });
        await server.close();

        expect(response.statusCode).toBe(401);
    });
});

describe('GET /api/operations/grid/usage', () => {
    it('serves the groups with their share of the results and the names of the parties', async () => {
        const { server, cookies, calls } = buildTestServer(
            'tenant',
            [],
            wireGridStats(),
            [],
            [],
            [],
            [],
            undefined,
            wireGridSeries(),
            wireNodeSeries(),
            wireGridUsage(),
            [{ id: 'aaaaaaaa-aaaa-4aaa-8aaa-aaaaaaaaaaaa', full_name: 'Desk A', short_code: 'A' }],
        );

        const response = await server.inject({
            method: 'GET',
            url: '/api/operations/grid/usage',
            cookies,
        });
        await server.close();

        expect(response.statusCode).toBe(200);
        const body = response.json<{
            group_kind: string;
            groups: { key: string; name: string | null; results: number; share: number }[];
        }>();
        expect(body.group_kind).toBe('party');
        expect(body.groups.map((group) => group.name)).toEqual(['Desk A', null]);
        expect(body.groups.map((group) => group.share)).toEqual([0.75, 0.25]);
        expect(calls.map((call) => call.subject)).toEqual([
            'compute.v1.ops.get_grid_usage',
            'refdata.v1.parties.list',
        ]);
    });

    it('states no share when the grid ran nothing', async () => {
        const { server, cookies } = buildTestServer(
            'tenant',
            [],
            wireGridStats(),
            [],
            [],
            [],
            [],
            undefined,
            wireGridSeries(),
            wireNodeSeries(),
            wireGridUsage({
                keys: ['bbbbbbbb-bbbb-4bbb-8bbb-bbbbbbbbbbbb'],
                batches: [1],
                workunits: [1],
                results: [0],
                results_unsent: [0],
                results_in_progress: [0],
                results_done: [0],
                outcomes_success: [0],
                outcomes_failed: [0],
            }),
        );

        const response = await server.inject({
            method: 'GET',
            url: '/api/operations/grid/usage',
            cookies,
        });
        await server.close();

        expect(response.statusCode).toBe(200);
        expect(response.json<{ groups: { share: number }[] }>().groups[0]?.share).toBe(0);
    });

    it('serves the wait of the oldest waiting job of each party', async () => {
        const { server, cookies } = buildTestServer('tenant-administration', [], wireGridStats());

        const response = await server.inject({
            method: 'GET',
            url: '/api/operations/grid/usage',
            cookies,
        });
        await server.close();

        expect(response.statusCode).toBe(200);
        expect(
            response
                .json<{ groups: { oldest_unsent_seconds: number }[] }>()
                .groups.map((group) => group.oldest_unsent_seconds),
        ).toEqual([90, 0]);
    });

    it('takes no query fields', async () => {
        const { server, cookies, calls } = buildTestServer('tenant', []);

        const response = await server.inject({
            method: 'GET',
            url: '/api/operations/grid/usage?tenant=all',
            cookies,
        });
        await server.close();

        expect(response.statusCode).toBe(400);
        expect(calls).toEqual([]);
    });

    it('refuses an anonymous caller', async () => {
        const { server } = buildTestServer('tenant', []);

        const response = await server.inject({
            method: 'GET',
            url: '/api/operations/grid/usage',
        });
        await server.close();

        expect(response.statusCode).toBe(401);
    });
});

describe('GET /api/operations/grid/usage for an operator', () => {
    const TENANTS = [
        wireUsageTenant(SYSTEM_TENANT, 'system', 'System'),
        wireUsageTenant(ACME_TENANT_ID, 'acme_corporation', 'Acme Corporation'),
        wireUsageTenant(BARCLAYS_TENANT_ID, 'barclays', 'Barclays Plc'),
    ];
    const ACME_USAGE = wireGridUsage({
        keys: ['aaaaaaaa-aaaa-4aaa-8aaa-aaaaaaaaaaaa', 'bbbbbbbb-bbbb-4bbb-8bbb-bbbbbbbbbbbb'],
        batches: [2, 1],
        workunits: [20, 10],
        results: [20, 10],
        results_unsent: [0, 0],
        results_in_progress: [0, 0],
        results_done: [20, 10],
        outcomes_success: [20, 10],
        outcomes_failed: [0, 0],
        oldest_unsent_seconds: [120, 5400],
    });
    const BARCLAYS_USAGE = wireGridUsage({
        keys: ['cccccccc-cccc-4ccc-8ccc-cccccccccccc'],
        batches: [1],
        workunits: [10],
        results: [10],
        results_unsent: [0],
        results_in_progress: [0],
        results_done: [10],
        outcomes_success: [10],
        outcomes_failed: [0],
        oldest_unsent_seconds: [0],
    });
    const SYSTEM_USAGE = wireGridUsage({
        keys: [''],
        batches: [0],
        workunits: [0],
        results: [0],
        results_unsent: [0],
        results_in_progress: [0],
        results_done: [0],
        outcomes_success: [0],
        outcomes_failed: [0],
        oldest_unsent_seconds: [0],
    });

    function operatorServer(
        usageByTenant: Readonly<Record<string, Record<string, unknown> | Error>>,
    ) {
        return buildTestServer(
            'system-administration',
            [],
            wireGridStats(),
            [],
            [],
            [],
            [],
            undefined,
            wireGridSeries(),
            wireNodeSeries(),
            SYSTEM_USAGE,
            [],
            TENANTS,
            usageByTenant,
        );
    }

    it('enters each other tenant, reads its usage there and totals it by tenant', async () => {
        const { server, cookies, calls } = operatorServer({
            [ACME_TENANT_ID]: ACME_USAGE,
            [BARCLAYS_TENANT_ID]: BARCLAYS_USAGE,
        });

        const response = await server.inject({
            method: 'GET',
            url: '/api/operations/grid/usage',
            cookies,
        });
        await server.close();

        expect(response.statusCode).toBe(200);
        const body = response.json<{
            group_kind: string;
            groups: {
                name: string;
                results: number;
                share: number;
                oldest_unsent_seconds: number;
                unavailable: boolean;
            }[];
        }>();
        expect(body.group_kind).toBe('tenant');
        expect(body.groups.map((group) => group.name)).toEqual([
            'System',
            'Acme Corporation',
            'Barclays Plc',
        ]);
        expect(body.groups.map((group) => group.results)).toEqual([0, 30, 10]);
        expect(body.groups.map((group) => group.share)).toEqual([0, 0.75, 0.25]);
        // A tenant's wait is the longest wait of its parties.
        expect(body.groups.map((group) => group.oldest_unsent_seconds)).toEqual([0, 5400, 0]);
        // The session's own tenant is read as the session and the others are entered.
        const entered = calls.filter((call) => call.subject === 'enter').map((call) => call.body);
        expect(entered).toEqual([ACME_TENANT_ID, BARCLAYS_TENANT_ID]);
        expect(calls.filter((call) => call.subject === 'leave')).toHaveLength(2);
    });

    it('lists a tenant it could not read as unavailable and still serves the rest', async () => {
        const { server, cookies } = operatorServer({
            [ACME_TENANT_ID]: new Error('The tenant could not be entered.'),
            [BARCLAYS_TENANT_ID]: BARCLAYS_USAGE,
        });

        const response = await server.inject({
            method: 'GET',
            url: '/api/operations/grid/usage',
            cookies,
        });
        await server.close();

        expect(response.statusCode).toBe(200);
        const groups = response.json<{
            groups: { name: string; results: number; share: number; unavailable: boolean }[];
        }>().groups;
        const acme = groups.find((group) => group.name === 'Acme Corporation');
        const barclays = groups.find((group) => group.name === 'Barclays Plc');
        expect(acme?.unavailable).toBe(true);
        expect(acme?.results).toBe(0);
        expect(barclays?.unavailable).toBe(false);
        // The unreadable tenant is outside the total, so the share is of what could be read.
        expect(barclays?.share).toBe(1);
    });

    it('leaves the test infrastructure tenants out of the list it asks for', async () => {
        const { server, cookies, calls } = operatorServer({});

        await server.inject({ method: 'GET', url: '/api/operations/grid/usage', cookies });
        await server.close();

        const listed = calls.find((call) => call.subject === 'iam.v1.tenants.list');
        const filter = (listed?.body as { filter: { type_one_of: string[] } }).filter;
        expect(filter.type_one_of).toEqual(['production', 'system']);
    });

    it('refuses an operator without the read of the deployment as a whole', async () => {
        const { server, cookies, calls } = buildTestServer(
            'system-administration',
            [],
            wireGridStats(),
            [],
            [],
            [],
            [],
            ['*'],
        );

        const response = await server.inject({
            method: 'GET',
            url: '/api/operations/grid/usage',
            cookies,
        });
        await server.close();

        expect(response.statusCode).toBe(403);
        expect(calls.filter((call) => call.subject === 'enter')).toEqual([]);
    });
});

describe('GET /api/operations/grid', () => {
    /* The registry's service name; the screen calls the agent a runner. */
    const RUNNER = 'ores.compute.wrapper';

    /** One runner slot as the roster answers it. */
    function runnerSlot(overrides: Record<string, unknown> = {}): Record<string, unknown> {
        return wireSlot({
            service_name: RUNNER,
            display_name: 'Compute runner',
            slot: 1,
            host_id: HOST,
            ...overrides,
        });
    }

    it('answers the summary, names the nodes, and folds each runner onto its node', async () => {
        const { server, cookies, calls } = buildTestServer('system-administration', [
            runnerSlot(),
            runnerSlot({
                slot: 2,
                instance_id: null,
                state: 'missing',
                host_id: null,
                version: null,
                sampled_at: null,
            }),
            // A slot of another service on the same host must not be folded in.
            wireSlot({ host_id: HOST, state: 'lost', version: 'v0.0.1' }),
        ]);

        const response = await server.inject({
            method: 'GET',
            url: '/api/operations/grid',
            cookies,
        });
        await server.close();

        expect(response.statusCode).toBe(200);
        const body = response.json() as GridBody;
        // The counters travel as stored, with the sample time beside them.
        expect(body.sampled_at).toBe('2026-10-04T14:31:02Z');
        expect(body.total_hosts).toBe(2);
        // The node the host registry knows is named by its display name; the one
        // it does not keeps its row with no name, so its id is never printed as
        // if it were one.
        expect(body.nodes.map((node) => node.host)).toEqual(['Grid 01', null]);
        expect(body.nodes[1]?.host_id).toBe(UNKNOWN_HOST);
        expect(body.nodes[0]?.tasks_failed).toBe(2);
        // The hardware the host row holds travels on the node, and a node whose host
        // the registry does not know has none rather than a guess.
        expect(body.nodes[0]?.cpu_count).toBe(8);
        expect(body.nodes[0]?.ram_mb).toBe(32768);
        expect(body.nodes[1]?.cpu_count).toBe(0);
        expect(body.nodes[1]?.ram_mb).toBe(0);
        expect(body.nodes[0]?.max_task_duration_ms).toBe(51_000);
        // The runner is folded onto the node it reports for, so the node its
        // host id names carries that instance's state, version and id.
        expect(body.nodes.map((node) => node.state)).toEqual(['running', 'missing']);
        expect(body.nodes[0]?.instance_id).toBe(INSTANCE);
        expect(body.nodes[0]?.version).toBe('v0.0.25');
        // A node no runner reports for keeps its row with nothing to name.
        expect(body.nodes[1]?.instance_id).toBeNull();
        expect(body.nodes[1]?.version).toBeNull();
        expect(calls).toEqual([
            { subject: 'compute.v1.ops.get_grid_stats', body: {} },
            { subject: 'compute.v1.hosts.list', body: {} },
            { subject: 'telemetry.v1.ops.get_service_roster', body: {} },
        ]);
    });

    it('names a node by its registered display name, not by its external id', async () => {
        const { server, cookies } = buildTestServer(
            'system-administration',
            [runnerSlot()],
            wireGridStats(),
            [wireHost({ external_id: HOST, display_name: 'quiet-yak-4f2a' })],
        );

        const response = await server.inject({
            method: 'GET',
            url: '/api/operations/grid',
            cookies,
        });
        await server.close();

        expect(response.statusCode).toBe(200);
        const body = response.json() as GridBody;
        expect(body.nodes[0]?.host).toBe('quiet-yak-4f2a');
        expect(body.nodes[0]?.host).not.toBe(HOST);
        // The runner is placed on the node the host registry names.
        expect(body.nodes[0]?.state).toBe('running');
    });

    it('falls back to the external id when a host has no display name', async () => {
        const { server, cookies } = buildTestServer(
            'system-administration',
            [runnerSlot()],
            wireGridStats(),
            [wireHost({ display_name: null })],
        );

        const response = await server.inject({
            method: 'GET',
            url: '/api/operations/grid',
            cookies,
        });
        await server.close();

        expect(response.statusCode).toBe(200);
        expect((response.json() as GridBody).nodes[0]?.host).toBe('grid-01.example.com');
    });

    it('answers no sample time, rather than a zeroed one, when none is stored', async () => {
        const { server, cookies } = buildTestServer(
            'system-administration',
            [runnerSlot()],
            wireGridStats({ sampled_at: '' }),
        );

        const response = await server.inject({
            method: 'GET',
            url: '/api/operations/grid',
            cookies,
        });
        await server.close();

        expect(response.statusCode).toBe(200);
        expect((response.json() as GridBody).sampled_at).toBeNull();
    });

    it('refuses a query field the read does not take', async () => {
        const { server, cookies, calls } = buildTestServer('system-administration', [runnerSlot()]);

        const response = await server.inject({
            method: 'GET',
            url: '/api/operations/grid?tenant=acme',
            cookies,
        });
        await server.close();

        expect(response.statusCode).toBe(400);
        expect(response.json()).toMatchObject({ code: 'invalid-request' });
        // Refused at the boundary: nothing was read from the deployment.
        expect(calls).toEqual([]);
    });

    it('refuses a session that does not act on the deployment', async () => {
        const { server, cookies, calls } = buildTestServer('tenant-administration', [runnerSlot()]);

        const response = await server.inject({
            method: 'GET',
            url: '/api/operations/grid',
            cookies,
        });
        await server.close();

        expect(response.statusCode).toBe(403);
        expect(response.json()).toMatchObject({ code: 'forbidden' });
        // Refused at the boundary: nothing was read from the deployment.
        expect(calls).toEqual([]);
    });

    it('refuses a caller with no session at all', async () => {
        const { server } = buildTestServer('system-administration', [runnerSlot()]);

        const response = await server.inject({ method: 'GET', url: '/api/operations/grid' });
        await server.close();

        expect(response.statusCode).toBe(401);
    });
});

describe('the age a roster row is marked with', () => {
    const NOW = Date.UTC(2026, 9, 4, 14, 32, 5);

    it('is the seconds since the instance reported', () => {
        expect(secondsSinceReport('2026-10-04T14:32:00Z', NOW)).toBe(5);
        expect(secondsSinceReport('2026-10-04T14:27:05Z', NOW)).toBe(300);
    });

    it('is nothing when the slot never reported, or its time is unreadable', () => {
        expect(secondsSinceReport(null, NOW)).toBeNull();
        expect(secondsSinceReport('', NOW)).toBeNull();
        expect(secondsSinceReport('not a time', NOW)).toBeNull();
    });

    it('is never negative when the report time is ahead of the clock', () => {
        expect(secondsSinceReport('2026-10-04T14:32:10Z', NOW)).toBe(0);
    });
});

/** One NATS server sample as the read answers it. */
function wireServerSample(overrides: Record<string, unknown> = {}): Record<string, unknown> {
    return {
        sampled_at: '2026-10-04T14:31:45Z',
        in_msgs: 1_240_512,
        out_msgs: 3_410_882,
        in_bytes: 220_200_960,
        out_bytes: 1_181_167_616,
        connections: 23,
        mem_bytes: 88_080_384,
        slow_consumers: 0,
        ...overrides,
    };
}

/** One stream sample as the read answers it. */
function wireStreamSample(overrides: Record<string, unknown> = {}): Record<string, unknown> {
    return {
        sampled_at: '2026-10-04T14:31:45Z',
        stream_name: 'ores_dev_test_workflow',
        messages: 12_004,
        bytes: 88_080_384,
        consumer_count: 2,
        ...overrides,
    };
}

const BUS_SITE = siteConfiguration();
const BUS_PREFIX = resolveBroker(BUS_SITE.configuration, BUS_SITE.environment).subjectPrefix;
const BUS_STREAMS = busStreamNames(BUS_PREFIX);

describe('GET /api/operations/bus', () => {
    it('answers the newest sample as the vitals and one row per stream', async () => {
        const samples = [
            wireServerSample(),
            wireServerSample({
                sampled_at: '2026-10-04T14:01:00Z',
                in_msgs: 1_228_110,
                out_msgs: 3_392_011,
                in_bytes: 208_666_624,
                out_bytes: 1_135_515_648,
                connections: 21,
                mem_bytes: 84_934_656,
            }),
        ];
        const streams = [
            wireStreamSample({ stream_name: BUS_STREAMS[3], messages: 12_004, bytes: 88_080_384 }),
            // A stream the deployment does not declare could never be read, so
            // it must not reach the table.
            wireStreamSample({ stream_name: 'a stream this deployment does not declare' }),
        ];
        const { server, cookies, calls } = buildTestServer(
            'system-administration',
            [wireSlot()],
            wireGridStats(),
            [wireHost()],
            samples,
            streams,
        );

        const response = await server.inject({
            method: 'GET',
            url: '/api/operations/bus?range=1h',
            cookies,
        });
        await server.close();

        expect(response.statusCode).toBe(200);
        const body = response.json() as {
            readonly sampled_at: string | null;
            readonly samples: readonly { readonly sampled_at: string }[];
            readonly streams: readonly { readonly stream_name: string }[];
        };
        // The newest sample dates the reading; the samples travel whole and
        // newest first, exactly as the read orders them.
        expect(body.sampled_at).toBe('2026-10-04T14:31:45Z');
        expect(body.samples.map((sample) => sample.sampled_at)).toEqual([
            '2026-10-04T14:31:45Z',
            '2026-10-04T14:01:00Z',
        ]);
        // One row per declared stream, and only one for the stream that has a
        // sample in the range.
        expect(body.streams.map((row) => row.stream_name)).toEqual([BUS_STREAMS[3]]);

        // One server read, then one stream read per declared stream, each with
        // both bounds of the same window and no overlap at the boundary.
        expect(calls[0]?.subject).toBe('telemetry.v1.nats_server_samples.list');
        const serverCall = calls[0]?.body as {
            readonly startTime: string;
            readonly endTime: string;
        };
        const windowSeconds =
            (fromWireTimestamp(serverCall.endTime).getTime() -
                fromWireTimestamp(serverCall.startTime).getTime()) /
            1000;
        expect(windowSeconds).toBe(3600);
        expect(calls).toHaveLength(1 + BUS_STREAMS.length);
        for (const [index, name] of BUS_STREAMS.entries()) {
            expect(calls[index + 1]).toMatchObject({
                subject: 'telemetry.v1.nats_stream_samples.list',
                body: { streamName: name },
            });
        }
    });

    it('answers an empty range as an empty list rather than a failure', async () => {
        const { server, cookies } = buildTestServer('system-administration', [wireSlot()]);

        const response = await server.inject({
            method: 'GET',
            url: '/api/operations/bus?range=15m',
            cookies,
        });
        await server.close();

        expect(response.statusCode).toBe(200);
        expect(response.json()).toMatchObject({ sampled_at: null, samples: [], streams: [] });
    });

    it('refuses a range the read does not know', async () => {
        const { server, cookies, calls } = buildTestServer('system-administration', [wireSlot()]);

        const response = await server.inject({
            method: 'GET',
            url: '/api/operations/bus?range=1y',
            cookies,
        });
        await server.close();

        expect(response.statusCode).toBe(400);
        expect(response.json()).toMatchObject({ code: 'invalid-request' });
        expect(calls).toEqual([]);
    });

    it('refuses a query field the read does not take', async () => {
        const { server, cookies, calls } = buildTestServer('system-administration', [wireSlot()]);

        const response = await server.inject({
            method: 'GET',
            url: '/api/operations/bus?range=1h&tenant=acme',
            cookies,
        });
        await server.close();

        expect(response.statusCode).toBe(400);
        expect(response.json()).toMatchObject({ code: 'invalid-request' });
        expect(calls).toEqual([]);
    });

    it('refuses a session that does not act on the deployment', async () => {
        const { server, cookies, calls } = buildTestServer('tenant-administration', [wireSlot()]);

        const response = await server.inject({
            method: 'GET',
            url: '/api/operations/bus?range=1h',
            cookies,
        });
        await server.close();

        expect(response.statusCode).toBe(403);
        expect(response.json()).toMatchObject({ code: 'forbidden' });
        expect(calls).toEqual([]);
    });

    it('refuses a caller with no session at all', async () => {
        const { server } = buildTestServer('system-administration', [wireSlot()]);

        const response = await server.inject({
            method: 'GET',
            url: '/api/operations/bus?range=1h',
        });
        await server.close();

        expect(response.statusCode).toBe(401);
    });
});

describe('the window a bus range names', () => {
    const NOW = Date.UTC(2026, 9, 4, 14, 32, 0);

    it('is open at its end, so adjacent windows tile without overlapping', () => {
        const hour = busWindow('1h', NOW);
        expect(hour.start).toBe(toWireTimestamp(new Date(NOW - 60 * 60 * 1000)));
        expect(hour.end).toBe(toWireTimestamp(new Date(NOW)));
    });

    it('is as long as the preset it names', () => {
        for (const [range, minutes] of [
            ['15m', 15],
            ['1h', 60],
            ['6h', 360],
        ] as const) {
            const window = busWindow(range, NOW);
            const seconds =
                (fromWireTimestamp(window.end).getTime() -
                    fromWireTimestamp(window.start).getTime()) /
                1000;
            expect(seconds).toBe(minutes * 60);
        }
    });
});

describe('the stream names a bus window reads', () => {
    it('are the deployment’s own, from the broker prefix', () => {
        expect(busStreamNames('ores.dev.local2')).toEqual([
            'ores_dev_local2_marketdata_ticks',
            'ores_dev_local2_synthetic_ticks',
            'ores_dev_local2_synthetic_sandbox_ticks',
            'ores_dev_local2_workflow',
            'ores_dev_local2_compute_assignments',
        ]);
    });
});

/** One log entry as the read answers it. Every stored entry is source server. */
function wireLogEntry(overrides: Record<string, unknown> = {}): Record<string, unknown> {
    return {
        id: '11111111-1111-4111-8111-111111111111',
        timestamp: '2026-10-04T14:31:02Z',
        source: 'server',
        source_name: 'ores.compute.service',
        session_id: null,
        account_id: null,
        level: 'error',
        component: 'ores.compute.poller',
        message: 'fetch failed, retrying',
        tag: 'compute.fetch',
        recorded_at: '2026-10-04T14:31:03Z',
        ...overrides,
    };
}

/** The log read's answer as the browser reads it. */
interface LogsBody {
    readonly read_at: string | null;
    readonly entries: readonly { readonly id: string; readonly level: string }[];
    readonly total: number;
    readonly limit: number;
    readonly offset: number;
}

/** A log histogram as the wire client answers it. */
function wireLogHistogram(overrides: Record<string, unknown> = {}): Record<string, unknown> {
    return {
        startTime: '2026-10-04T14:00:00.000000Z',
        bucketSeconds: 300,
        bucketCount: 12,
        errorCount: [0, 1, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0],
        warnCount: [2, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0],
        infoCount: [1, 1, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0],
        debugCount: [0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0],
        otherCount: [0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0],
        ...overrides,
    };
}

/** The histogram as the browser reads it. */
interface LogsHistogramBody {
    readonly read_at: string | null;
    readonly start_time: string;
    readonly bucket_seconds: number;
    readonly bucket_count: number;
    readonly error_count: readonly number[];
    readonly warn_count: readonly number[];
    readonly info_count: readonly number[];
    readonly debug_count: readonly number[];
    readonly other_count: readonly number[];
}

describe('GET /api/operations/logs', () => {
    it('carries every filter to one read, and answers the page with its total', async () => {
        const { server, cookies, calls } = buildTestServer(
            'system-administration',
            [wireSlot()],
            wireGridStats(),
            [wireHost()],
            [],
            [],
            [
                wireLogEntry(),
                wireLogEntry({
                    id: '22222222-2222-4222-8222-222222222222',
                    level: 'warn',
                }),
            ],
        );

        const query = new URLSearchParams({
            range: '1h',
            level: 'error',
            source: 'server',
            service: 'ores.compute.a,ores.compute.b',
            component: 'ores.compute.poller',
            tag: 'compute.fetch',
            message: 'fetch',
        });
        const response = await server.inject({
            method: 'GET',
            url: `/api/operations/logs?${query.toString()}`,
            cookies,
        });
        await server.close();

        expect(response.statusCode).toBe(200);
        const body = response.json() as LogsBody;
        // The count is the whole set the filter matches, not the page.
        expect(body.total).toBe(2);
        expect(body.entries).toHaveLength(2);
        expect(body.limit).toBe(100);
        expect(body.offset).toBe(0);
        // The read time is the deployment's, in the wire spelling the screens
        // label UTC.
        expect(body.read_at).toMatch(/^\d{4}-\d{2}-\d{2}T\d{2}:\d{2}:\d{2}\.\d{6}Z$/);

        // One call, carrying every filter at once: the read combines them with
        // AND, so the BFF narrows nothing itself.
        expect(calls).toHaveLength(1);
        expect(calls[0]?.subject).toBe('telemetry.v1.logs.list');
        expect(calls[0]?.body).toMatchObject({
            level: 'error',
            source: 'server',
            sourceNames: ['ores.compute.a', 'ores.compute.b'],
            component: 'ores.compute.poller',
            tag: 'compute.fetch',
            messageContains: 'fetch',
            offset: 0,
            limit: 100,
        });
        const call = calls[0]?.body as { readonly startTime: string; readonly endTime: string };
        const windowSeconds =
            (fromWireTimestamp(call.endTime).getTime() -
                fromWireTimestamp(call.startTime).getTime()) /
            1000;
        expect(windowSeconds).toBe(3600);
    });

    it('sends nothing for the filters the person left off', async () => {
        const { server, cookies, calls } = buildTestServer('system-administration', [wireSlot()]);

        const response = await server.inject({
            method: 'GET',
            url: '/api/operations/logs?range=15m',
            cookies,
        });
        await server.close();

        expect(response.statusCode).toBe(200);
        const body = response.json() as LogsBody;
        expect(body.offset).toBe(0);
        expect(body.limit).toBe(100);
        expect(calls[0]?.body).toMatchObject({
            level: null,
            source: null,
            sourceNames: [],
            component: null,
            tag: null,
            messageContains: null,
            offset: 0,
            limit: 100,
        });
        const call = calls[0]?.body as { readonly startTime: string; readonly endTime: string };
        const windowSeconds =
            (fromWireTimestamp(call.endTime).getTime() -
                fromWireTimestamp(call.startTime).getTime()) /
            1000;
        expect(windowSeconds).toBe(900);
    });

    it('pages by the limit and offset the screen asked for', async () => {
        const { server, cookies, calls } = buildTestServer(
            'system-administration',
            [wireSlot()],
            wireGridStats(),
            [wireHost()],
            [],
            [],
            [wireLogEntry()],
        );

        const response = await server.inject({
            method: 'GET',
            url: '/api/operations/logs?range=1h&offset=100&limit=50',
            cookies,
        });
        await server.close();

        expect(response.statusCode).toBe(200);
        const body = response.json() as LogsBody;
        expect(body.offset).toBe(100);
        expect(body.limit).toBe(50);
        expect(body.total).toBe(1);
        // The page past the end is empty, and the total still says what the
        // filter matches.
        expect(body.entries).toEqual([]);
        expect(calls[0]?.body).toMatchObject({ offset: 100, limit: 50 });
    });

    it('refuses the client source, which the store can never hold', async () => {
        const { server, cookies, calls } = buildTestServer('system-administration', [wireSlot()]);

        const response = await server.inject({
            method: 'GET',
            url: '/api/operations/logs?range=1h&source=client',
            cookies,
        });
        await server.close();

        expect(response.statusCode).toBe(400);
        expect(response.json()).toMatchObject({ code: 'invalid-request' });
        expect(calls).toEqual([]);
    });

    it('refuses a range the read does not know', async () => {
        const { server, cookies, calls } = buildTestServer('system-administration', [wireSlot()]);

        const response = await server.inject({
            method: 'GET',
            url: '/api/operations/logs?range=1y',
            cookies,
        });
        await server.close();

        expect(response.statusCode).toBe(400);
        expect(response.json()).toMatchObject({ code: 'invalid-request' });
        expect(calls).toEqual([]);
    });

    it('refuses a query field the read does not take', async () => {
        const { server, cookies, calls } = buildTestServer('system-administration', [wireSlot()]);

        const response = await server.inject({
            method: 'GET',
            url: '/api/operations/logs?range=1h&tenant=acme',
            cookies,
        });
        await server.close();

        expect(response.statusCode).toBe(400);
        expect(response.json()).toMatchObject({ code: 'invalid-request' });
        expect(calls).toEqual([]);
    });

    it('refuses a session that does not act on the deployment', async () => {
        const { server, cookies, calls } = buildTestServer('tenant-administration', [wireSlot()]);

        const response = await server.inject({
            method: 'GET',
            url: '/api/operations/logs?range=1h',
            cookies,
        });
        await server.close();

        expect(response.statusCode).toBe(403);
        expect(response.json()).toMatchObject({ code: 'forbidden' });
        expect(calls).toEqual([]);
    });

    it('refuses a caller with no session at all', async () => {
        const { server } = buildTestServer('system-administration', [wireSlot()]);

        const response = await server.inject({
            method: 'GET',
            url: '/api/operations/logs?range=1h',
        });
        await server.close();

        expect(response.statusCode).toBe(401);
    });

    it('narrows the table to the bucket a click drilled into', async () => {
        const { server, cookies, calls } = buildTestServer(
            'system-administration',
            [wireSlot()],
            wireGridStats(),
            [wireHost()],
            [],
            [],
            [wireLogEntry()],
        );

        const start = '2026-10-04T14:05:00.000000Z';
        const end = '2026-10-04T14:10:00.000000Z';
        const query = new URLSearchParams({ range: '1h', start, end });
        const response = await server.inject({
            method: 'GET',
            url: `/api/operations/logs?${query.toString()}`,
            cookies,
        });
        await server.close();

        expect(response.statusCode).toBe(200);
        expect(calls[0]?.body).toMatchObject({ startTime: start, endTime: end });
    });

    it('refuses a drilled window that states only one instant', async () => {
        const { server, cookies, calls } = buildTestServer('system-administration', [wireSlot()]);

        const response = await server.inject({
            method: 'GET',
            url: '/api/operations/logs?range=1h&start=2026-10-04T14:05:00.000000Z',
            cookies,
        });
        await server.close();

        expect(response.statusCode).toBe(400);
        expect(response.json()).toMatchObject({ code: 'invalid-request' });
        expect(calls).toEqual([]);
    });

    it('refuses a drilled window longer than the widest preset', async () => {
        const { server, cookies, calls } = buildTestServer('system-administration', [wireSlot()]);

        const response = await server.inject({
            method: 'GET',
            url:
                '/api/operations/logs?range=1h' +
                '&start=2026-10-01T00:00:00.000000Z' +
                '&end=2026-10-04T00:00:00.000000Z',
            cookies,
        });
        await server.close();

        expect(response.statusCode).toBe(400);
        expect(response.json()).toMatchObject({ code: 'invalid-request' });
        expect(calls).toEqual([]);
    });
});

describe('GET /api/operations/logs/histogram', () => {
    it('counts the whole filter per bucket, and never a page', async () => {
        const { server, cookies, calls } = buildTestServer('system-administration', [wireSlot()]);

        const query = new URLSearchParams({
            range: '1h',
            level: 'error',
            service: 'ores.compute.a',
            component: 'ores.compute.poller',
        });
        const response = await server.inject({
            method: 'GET',
            url: `/api/operations/logs/histogram?${query.toString()}`,
            cookies,
        });
        await server.close();

        expect(response.statusCode).toBe(200);
        const body = response.json() as LogsHistogramBody;
        expect(body.bucket_seconds).toBe(300);
        expect(body.bucket_count).toBe(12);
        expect(body.error_count[1]).toBe(1);
        expect(body.warn_count[0]).toBe(2);
        expect(body.info_count).toEqual([1, 1, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0]);
        expect(body.read_at).toMatch(/^\d{4}-\d{2}-\d{2}T\d{2}:\d{2}:\d{2}\.\d{6}Z$/);

        expect(calls).toHaveLength(1);
        expect(calls[0]?.subject).toBe('telemetry.v1.logs.histogram');
        expect(calls[0]?.body).toMatchObject({
            bucketSeconds: 300,
            level: 'error',
            sourceNames: ['ores.compute.a'],
            component: 'ores.compute.poller',
        });
        const call = calls[0]?.body as { readonly startTime: string; readonly endTime: string };
        const windowSeconds =
            (fromWireTimestamp(call.endTime).getTime() -
                fromWireTimestamp(call.startTime).getTime()) /
            1000;
        expect(windowSeconds).toBe(3600);
    });

    it('charts each range at a width that divides it into a few dozen bars', () => {
        expect(logBucketSeconds('15m')).toBe(60);
        expect(logBucketSeconds('1h')).toBe(300);
        expect(logBucketSeconds('6h')).toBe(900);
        expect(logBucketSeconds('24h')).toBe(3600);
    });

    it('refuses a page, which the count does not take', async () => {
        const { server, cookies, calls } = buildTestServer('system-administration', [wireSlot()]);

        const response = await server.inject({
            method: 'GET',
            url: '/api/operations/logs/histogram?range=1h&offset=100',
            cookies,
        });
        await server.close();

        expect(response.statusCode).toBe(400);
        expect(response.json()).toMatchObject({ code: 'invalid-request' });
        expect(calls).toEqual([]);
    });

    it('refuses a session that does not act on the deployment', async () => {
        const { server, cookies, calls } = buildTestServer('tenant-administration', [wireSlot()]);

        const response = await server.inject({
            method: 'GET',
            url: '/api/operations/logs/histogram?range=1h',
            cookies,
        });
        await server.close();

        expect(response.statusCode).toBe(403);
        expect(calls).toEqual([]);
    });
});

describe('the window a logs range names', () => {
    const NOW = Date.UTC(2026, 9, 4, 14, 32, 0);

    it('is open at its end, so adjacent windows tile without overlapping', () => {
        const day = logWindow('24h', NOW);
        expect(day.start).toBe(toWireTimestamp(new Date(NOW - 24 * 60 * 60 * 1000)));
        expect(day.end).toBe(toWireTimestamp(new Date(NOW)));
    });

    it('is as long as the preset it names', () => {
        for (const [range, minutes] of [
            ['15m', 15],
            ['1h', 60],
            ['6h', 360],
            ['24h', 1440],
        ] as const) {
            const window = logWindow(range, NOW);
            const seconds =
                (fromWireTimestamp(window.end).getTime() -
                    fromWireTimestamp(window.start).getTime()) /
                1000;
            expect(seconds).toBe(minutes * 60);
        }
    });
});
