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
import type { OresClient } from '@ores/wire-protocol';
import type { Config } from './config.js';
import { buildServer, sessionCookieName } from './server.js';
import { createSessionStore } from './sessions.js';
import { loadSiteConfiguration, SITE_CONFIG_VARIABLE } from './site-config.js';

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

const ok = { outcome: 'ok', code: '', message: '' };

function buildTestServer(
    replies: Readonly<Record<string, unknown>>,
    tenantId = '44444444-4444-4444-4444-444444444444',
): {
    readonly server: ReturnType<typeof buildServer>;
    readonly sessionId: string;
    readonly calls: { subject: string; body: unknown }[];
    readonly publish: (subject: string, message: unknown) => void;
} {
    const sessions = createSessionStore({ ttlSeconds: 60 });
    const calls: { subject: string; body: unknown }[] = [];
    const listeners = new Map<string, (message: unknown) => void>();
    const client = {
        subscribeToMessages(
            subject: string,
            schema: { parse: (value: unknown) => unknown },
            onMessage: (message: unknown) => void,
        ): () => void {
            listeners.set(subject, (message) => onMessage(schema.parse(message)));
            return () => listeners.delete(subject);
        },
        async callAuthenticated(
            subject: string,
            body: unknown,
            schema: { parse: (value: unknown) => unknown },
        ): Promise<unknown> {
            calls.push({ subject, body });
            if (!(subject in replies)) {
                throw new Error(`No canned reply for ${subject}`);
            }
            return schema.parse(replies[subject]);
        },
        async close(): Promise<void> {
            return undefined;
        },
    } as unknown as OresClient;
    const session = sessions.create({
        client,
        session: null,
        username: 'tenant_admin',
        email: 'tenant_admin@acme.example',
        accountId: '11111111-1111-1111-1111-111111111111',
        tenantId,
        tenantName: 'Acme',
        mode: 'tenant-administration',
        version: 'v0.0.25 (test)',
        availableParties: [],
        accessLifetimeSeconds: 1800,
        passwordResetRequired: false,
        sessionId: '33333333-3333-3333-3333-333333333333',
    });
    return {
        server: buildServer({
            config,
            site: siteConfiguration(),
            sessions,
            createClient: () => ({ client, connect: async () => undefined }),
        }),
        sessionId: session.id,
        calls,
        publish: (subject, message) => listeners.get(subject)?.(message),
    };
}

function send(
    server: ReturnType<typeof buildServer>,
    sessionId: string,
    method: 'GET' | 'POST' | 'PUT' | 'DELETE',
    url: string,
    payload?: unknown,
): ReturnType<ReturnType<typeof buildServer>['inject']> {
    return server.inject({
        method,
        url,
        cookies: { [SESSION_COOKIE]: sessionId },
        ...(payload === undefined ? {} : { payload: payload as Record<string, unknown> }),
    });
}

const ID = '55555555-5555-4555-8555-555555555555';
const OTHER = '66666666-6666-4666-8666-666666666666';
const COLLECTION_ID = '77777777-7777-4777-8777-777777777777';
const COLLECTION = '88888888-8888-4888-8888-888888888888';
const INTENT = { reason_code: 'common.correction', commentary: '' };
const SYSTEM_TENANT = 'ffffffff-ffff-ffff-ffff-ffffffffffff';

const COMPONENT = {
    id: ID,
    fx_spot_config_id: OTHER,
    component_index: 0,
    description: 'calm',
    mean: 0,
    stdev: 0.01,
    weight: 0.8,
};

describe('synthetic resource routes', () => {
    it('lists the resources with the permission each write needs, and the read only ones say why', async () => {
        const { server, sessionId } = buildTestServer({});
        const response = await send(server, sessionId, 'GET', '/api/synthetic');
        const resources = response.json().resources as {
            key: string;
            writable: boolean;
            readOnlyBecause: string | null;
            writePermission: string;
        }[];
        expect(resources.map((resource) => resource.key)).toEqual([
            'folders',
            'collections',
            'providers',
            'fx-feeds',
            'gmm-components',
            'ir-curve-feeds',
            'ir-parameter-values',
            'ir-template-entries',
            'variance-calibrations',
            'variance-calibration-inputs',
            'variance-calibration-input-points',
            'fx-vol-surface-feeds',
            'fx-vol-surface-feed-expiries',
            'vol-contributors',
            'swaption-vol-surface-feeds',
            'swaption-vol-views',
            'cap-floor-vol-surface-feeds',
            'cap-floor-vol-views',
            'fx-vol-views',
            'process-types',
            'ir-curve-index-families',
            'parameter-definitions',
            'tenors',
            'instrument-codes',
            'payment-frequencies',
        ]);
        const tenors = resources.find((resource) => resource.key === 'tenors');
        expect(tenors?.writable).toBe(false);
        expect(tenors?.readOnlyBecause).toContain('reference data');
        const definitions = resources.find((resource) => resource.key === 'parameter-definitions');
        expect(definitions?.writable).toBe(false);
        expect(definitions?.readOnlyBecause).toContain('name alone');
        const mixture = resources.find((resource) => resource.key === 'gmm-components');
        expect(mixture?.writePermission).toBe('synthetic::gmm_components:write');
        const providers = resources.find((resource) => resource.key === 'providers');
        expect(providers?.writable).toBe(false);
        expect(providers?.readOnlyBecause).toContain('catalogue');
        const calibrations = resources.find((r) => r.key === 'variance-calibrations');
        expect(calibrations?.writable).toBe(false);
        expect(calibrations?.readOnlyBecause).toContain('decided by a review');
        const swaptionViews = resources.find((r) => r.key === 'swaption-vol-views');
        expect(swaptionViews?.writable).toBe(false);
        expect(swaptionViews?.readOnlyBecause).toContain('seeded with its dataset');
    });

    it('reads every row of a resource, as of now and unfiltered', async () => {
        const { server, sessionId, calls } = buildTestServer({
            'synthetic.v1.fx_spot_generation_configs.list': {
                result: ok,
                fx_spot_generation_configs: [{ id: ID, base_currency_code: 'EUR' }],
            },
        });
        const response = await send(server, sessionId, 'GET', '/api/synthetic/fx-feeds');
        expect(response.statusCode).toBe(200);
        expect(response.json().rows).toEqual([{ id: ID, base_currency_code: 'EUR' }]);
        expect(calls[0]?.body).toMatchObject({ filter: null, as_of: null, offset: 0 });
    });

    it('reads one page searched and ordered on the server, with its total', async () => {
        const { server, sessionId, calls } = buildTestServer({
            'synthetic.v1.fx_spot_generation_configs.list': {
                result: ok,
                total: 31,
                fx_spot_generation_configs: [{ id: ID, base_currency_code: 'EUR' }],
            },
        });
        const response = await send(
            server,
            sessionId,
            'GET',
            '/api/synthetic/fx-feeds?offset=15&limit=15&search=eur&sort=source_name&descending=true',
        );
        expect(response.statusCode).toBe(200);
        expect(response.json()).toEqual({
            rows: [{ id: ID, base_currency_code: 'EUR' }],
            total: 31,
        });
        expect(calls[0]?.body).toEqual({
            offset: 15,
            limit: 15,
            order: { field: 'source_name', descending: true },
            filter: { id_one_of: null, search: 'eur' },
            as_of: null,
        });
    });

    it('refuses an order or a search the model does not declare, before any call', async () => {
        const { server, sessionId, calls } = buildTestServer({});
        const order = await send(
            server,
            sessionId,
            'GET',
            '/api/synthetic/fx-feeds?limit=15&sort=gmm_initial_price',
        );
        expect(order.statusCode).toBe(400);
        const search = await send(
            server,
            sessionId,
            'GET',
            '/api/synthetic/gmm-components?limit=15&search=calm',
        );
        expect(search.statusCode).toBe(400);
        expect(calls).toHaveLength(0);
    });

    it("reads one feed's mixture through its parent filter", async () => {
        const { server, sessionId, calls } = buildTestServer({
            'synthetic.v1.gmm_components.list': { result: ok, gmm_components: [COMPONENT] },
        });
        const response = await send(
            server,
            sessionId,
            'GET',
            `/api/synthetic/gmm-components/by/${OTHER}`,
        );
        expect(response.statusCode).toBe(200);
        expect(response.json().rows).toEqual([COMPONENT]);
        expect(calls[0]?.body).toMatchObject({
            filter: { fx_spot_config_id: OTHER, id_one_of: null, fx_spot_config_id_one_of: null },
        });
    });

    it('reads the template entries and the parameter values of one curve feed by its parent', async () => {
        const entry = { id: ID, ir_curve_config_id: OTHER, sequence_index: 0 };
        const value = { id: ID, config_id: OTHER, parameter_value: 0.04 };
        const { server, sessionId, calls } = buildTestServer({
            'synthetic.v1.ir_curve_template_entries.list': {
                result: ok,
                ir_curve_template_entries: [entry],
            },
            'synthetic.v1.ir_curve_generation_config_process_parameter_values.list': {
                result: ok,
                process_parameter_values: [value],
            },
        });
        const entries = await send(
            server,
            sessionId,
            'GET',
            `/api/synthetic/ir-template-entries/by/${OTHER}`,
        );
        const values = await send(
            server,
            sessionId,
            'GET',
            `/api/synthetic/ir-parameter-values/by/${OTHER}`,
        );
        expect(entries.json().rows).toEqual([entry]);
        expect(values.json().rows).toEqual([value]);
        expect(calls[0]?.body).toMatchObject({
            filter: { ir_curve_config_id: OTHER, id_one_of: null, ir_curve_config_id_one_of: null },
        });
        expect(calls[1]?.body).toMatchObject({
            filter: { config_id: OTHER, id_one_of: null, config_id_one_of: null },
        });
    });

    it('answers 404 for a parent read of a resource that has no parent', async () => {
        const { server, sessionId, calls } = buildTestServer({});
        const response = await send(server, sessionId, 'GET', `/api/synthetic/fx-feeds/by/${ID}`);
        expect(response.statusCode).toBe(404);
        expect(calls).toHaveLength(0);
    });

    it('answers 404 for a resource the table does not name', async () => {
        const { server, sessionId, calls } = buildTestServer({});
        const response = await send(server, sessionId, 'GET', '/api/synthetic/stub-feeds');
        expect(response.statusCode).toBe(404);
        expect(calls).toHaveLength(0);
    });

    it('reads a process type by its code through the code filter', async () => {
        const { server, sessionId, calls } = buildTestServer({
            'synthetic.v1.yield_curve_process_types.list': {
                result: ok,
                process_types: [{ code: 'vasicek', name: 'Vasicek' }],
            },
        });
        const response = await send(
            server,
            sessionId,
            'GET',
            '/api/synthetic/process-types/key/vasicek',
        );
        expect(response.json().row.name).toBe('Vasicek');
        expect(calls[0]?.body).toMatchObject({ filter: { code_one_of: ['vasicek'] }, limit: 1 });
        expect(Object.keys((calls[0]?.body as { filter: object }).filter)).toEqual(['code_one_of']);
    });

    it('reads one feed with every member of its filter, because the server refuses a missing one', async () => {
        const { server, sessionId, calls } = buildTestServer({
            'synthetic.v1.fx_spot_generation_configs.list': {
                result: ok,
                fx_spot_generation_configs: [
                    { id: ID, config_id: COLLECTION_ID, source_name: 'synthetic.bloomberg.eurusd' },
                ],
            },
            'synthetic.v1.market_data_generation_configs.list': {
                result: ok,
                market_data_generation_configs: [{ id: COLLECTION_ID, provider_code: 'bloomberg' }],
            },
            'synthetic.v1.feed_configs.list': { success: true, running_feeds: [] },
        });
        const response = await send(server, sessionId, 'GET', `/api/synthetic/fx-feeds/key/${ID}`);
        expect(response.statusCode).toBe(200);
        expect((calls[0]?.body as { filter: unknown }).filter).toEqual({
            id_one_of: [ID],
            search: null,
        });
    });

    it('names the provider of the collection a feed sits under and how the feed runs', async () => {
        const { server, sessionId, calls } = buildTestServer({
            'synthetic.v1.ir_curve_generation_configs.list': {
                result: ok,
                ir_curve_generation_configs: [
                    { id: ID, config_id: COLLECTION_ID, source_name: 'live.usdsofr' },
                ],
            },
            'synthetic.v1.market_data_generation_configs.list': {
                result: ok,
                market_data_generation_configs: [{ id: COLLECTION_ID, provider_code: 'lseg' }],
            },
            'synthetic.v1.feed_configs.list': {
                success: true,
                running_feeds: [{ source_name: 'live.usdsofr' }],
            },
        });
        const response = await send(
            server,
            sessionId,
            'GET',
            `/api/synthetic/ir-curve-feeds/key/${ID}`,
        );
        expect(response.json().row).toEqual({
            id: ID,
            config_id: COLLECTION_ID,
            source_name: 'live.usdsofr',
            provider_code: 'lseg',
            running: true,
            start: null,
        });
        expect(calls[1]?.body).toMatchObject({ filter: { id_one_of: [COLLECTION_ID] } });
    });

    it('reads a vol surface feed whose id the DQ publish derived, as a feed', async () => {
        const derived = 'de1e72b7-bae2-c70f-99a0-5185e7dc1c12';
        const { server, sessionId } = buildTestServer({
            'synthetic.v1.fx_vol_surface_feeds.list': {
                result: ok,
                fx_vol_surface_feeds: [
                    {
                        id: derived,
                        config_id: COLLECTION_ID,
                        source_name: 'synthetic.bloomberg.vol.audusd',
                    },
                ],
            },
            'synthetic.v1.market_data_generation_configs.list': {
                result: ok,
                market_data_generation_configs: [{ id: COLLECTION_ID, provider_code: 'bloomberg' }],
            },
            'synthetic.v1.feed_configs.list': { success: true, running_feeds: [] },
        });
        const response = await send(
            server,
            sessionId,
            'GET',
            `/api/synthetic/fx-vol-surface-feeds/key/${derived}`,
        );
        expect(response.statusCode).toBe(200);
        expect(response.json().row).toMatchObject({
            id: derived,
            provider_code: 'bloomberg',
            running: false,
        });
    });

    it('names the fixing a feed run started from, with the provider and the times', async () => {
        const start = {
            from_fixing: true,
            item: 'oresmd://fx/EUR?type=fixing&index=fx&source=ECB&ccy=USD',
            provider_code: 'ecb',
            vendor_id: 'EUR',
            value: '1.15',
            inverted: false,
            fixing_date: '2026-10-27',
            received_at: '2026-10-27T16:05:00.000000Z',
            window_days: 400,
            used: 261,
            hourly_spread: 0.0004,
            note: '',
        };
        const { server, sessionId } = buildTestServer({
            'synthetic.v1.fx_spot_generation_configs.list': {
                result: ok,
                fx_spot_generation_configs: [
                    { id: ID, config_id: COLLECTION_ID, source_name: 'synthetic.bloomberg.eurusd' },
                ],
            },
            'synthetic.v1.market_data_generation_configs.list': {
                result: ok,
                market_data_generation_configs: [{ id: COLLECTION_ID, provider_code: 'bloomberg' }],
            },
            'synthetic.v1.feed_configs.list': {
                success: true,
                running_feeds: [{ source_name: 'synthetic.bloomberg.eurusd', start }],
            },
        });
        const response = await send(server, sessionId, 'GET', `/api/synthetic/fx-feeds/key/${ID}`);
        expect(response.statusCode).toBe(200);
        expect(response.json().row).toMatchObject({ running: true, start });
    });

    it('reads a row that is not a feed without a provider, since only a feed sits under a collection', async () => {
        const { server, sessionId, calls } = buildTestServer({
            'synthetic.v1.gmm_components.list': {
                result: ok,
                gmm_components: [{ id: ID, weight: 0.5 }],
            },
        });
        const response = await send(
            server,
            sessionId,
            'GET',
            `/api/synthetic/gmm-components/key/${ID}`,
        );
        expect(response.json().row).toEqual({ id: ID, weight: 0.5 });
        expect(calls).toHaveLength(1);
    });

    it('reads a parameter definition by its id, never by the name types share', async () => {
        const { server, sessionId, calls } = buildTestServer({
            'synthetic.v1.yield_curve_process_parameter_definitions.list': {
                result: ok,
                parameter_definitions: [{ id: ID, parameter_name: 'kappa' }],
            },
        });
        const byId = await send(
            server,
            sessionId,
            'GET',
            `/api/synthetic/parameter-definitions/key/${ID}`,
        );
        expect(byId.statusCode).toBe(200);
        expect(calls[0]?.body).toMatchObject({ filter: { id_one_of: [ID] } });

        const byName = await send(
            server,
            sessionId,
            'GET',
            '/api/synthetic/parameter-definitions/key/kappa',
        );
        expect(byName.statusCode).toBe(400);
        expect(calls).toHaveLength(1);
    });

    it('answers 404 when no row has the key', async () => {
        const { server, sessionId } = buildTestServer({
            'synthetic.v1.gmm_components.list': { result: ok, gmm_components: [] },
        });
        const response = await send(
            server,
            sessionId,
            'GET',
            `/api/synthetic/gmm-components/key/${ID}`,
        );
        expect(response.statusCode).toBe(404);
    });
});

describe('synthetic calibration', () => {
    const POLICY_ID = '99999999-9999-4999-8999-999999999999';
    const fixed = (note: string) => ({ from_fixing: false, note });
    const policy = {
        from_policy_row: true,
        window_days: 60,
        variance_window_days: 730,
        variance_approval_mode: 'auto',
        variance_min_returns: 300,
        variance_require_starts_agree: false,
        variance_min_persistence: 0.85,
        variance_max_persistence: 0.99,
        variance_min_reaction: 0.02,
        allow_inverse: false,
        fallback_code: 'refuse',
        provider_order: ['ecb', 'boe'],
    };
    const policyRows = {
        'synthetic.v1.calibration_policies.list': {
            result: ok,
            policies: [
                {
                    id: POLICY_ID,
                    version: 3,
                    asset_class_code: 'fx',
                    variance_window_days: 730,
                    variance_approval_mode: 'auto',
                    variance_min_returns: 300,
                    variance_require_starts_agree: false,
                    variance_min_persistence: 0.85,
                    variance_max_persistence: 0.99,
                    variance_min_reaction: 0.02,
                },
            ],
        },
    };

    it('resolves every feed of a class and counts how each one started', async () => {
        const { server, sessionId, calls } = buildTestServer({
            ...policyRows,
            'synthetic.v1.ops.calibrate_feeds': {
                success: true,
                policy,
                feeds: [
                    {
                        config_id: ID,
                        source_name: 'synthetic.eurusd',
                        start: { from_fixing: true, item: 'oresmd://fx/EUR?type=fixing&ccy=USD' },
                        candidates: [
                            {
                                item: 'oresmd://fx/EUR?type=fixing&ccy=USD',
                                provider_code: 'ecb',
                                rank: 1,
                                state: 'chosen',
                                reason: 'the first candidate with a fixing',
                            },
                        ],
                    },
                    {
                        config_id: OTHER,
                        source_name: 'synthetic.usdjpy',
                        explicit_items: true,
                        start: fixed('No item has a fixing'),
                    },
                    {
                        config_id: COLLECTION,
                        source_name: 'synthetic.usdtry',
                        window_days_override: 30,
                        refused: true,
                        start: fixed('the class policy refuses to start without a fixing.'),
                    },
                ],
            },
        });
        const response = await send(server, sessionId, 'GET', '/api/synthetic/calibration/fx');
        expect(response.statusCode).toBe(200);
        expect(calls[0]).toEqual({
            subject: 'synthetic.v1.ops.calibrate_feeds',
            body: { asset_class_code: 'fx', config_id: '', apply: false },
        });
        const body = response.json();
        expect(body.policy).toEqual({ ...policy, version: 3 });
        expect(body.policyWritable).toBe(false);
        expect(body.feeds[0].candidates[0]).toMatchObject({
            provider_code: 'ecb',
            state: 'chosen',
        });
        expect(body.coverage).toEqual({
            total: 3,
            fromFixing: 1,
            keptFixed: 1,
            refused: 1,
            overridden: 2,
        });
    });

    it("passes a feed's variance calibration through to the browser", async () => {
        const variance = {
            input_id: '11111111-1111-4111-8111-111111111111',
            calibration_id: '22222222-2222-4222-8222-222222222222',
            state: 'proposed',
            state_reason: '',
            item: 'oresmd://fx/EUR?type=fixing&index=fx&source=ECB&ccy=USD',
            provider_code: 'ecb',
            inverted: false,
            window_days: 1826,
            window_end: '2026-11-02',
            point_count: 280,
            used_count: 279,
            alpha: 0.011,
            gamma: 0.023,
            beta: 0.932,
            persistence: 0.955,
            starting_variance_ratio: 0.8,
            starts: 4,
            starts_agreed: true,
        };
        const { server, sessionId } = buildTestServer({
            ...policyRows,
            'synthetic.v1.ops.calibrate_feeds': {
                success: true,
                policy,
                feeds: [
                    {
                        config_id: '33333333-3333-4333-8333-333333333333',
                        source_name: 'synthetic.bloomberg.eurusd',
                        start: { from_fixing: true, note: '' },
                        variance,
                        current_variance: { ...variance, method: 'authored', state: 'approved' },
                    },
                ],
            },
        });
        const response = await send(server, sessionId, 'GET', '/api/synthetic/calibration/fx');
        expect(response.statusCode).toBe(200);
        expect(response.json().feeds[0].variance).toMatchObject(variance);
        expect(response.json().feeds[0].current_variance).toMatchObject({
            calibration_id: variance.calibration_id,
            method: 'authored',
            state: 'approved',
        });
    });

    it('states the defaults, with no version, when the class has no policy row', async () => {
        const defaults = {
            from_policy_row: false,
            window_days: 90,
            variance_window_days: 1826,
            variance_approval_mode: 'manual',
            variance_min_returns: 250,
            variance_require_starts_agree: true,
            variance_min_persistence: 0.8,
            variance_max_persistence: 0.995,
            variance_min_reaction: 0.01,
            allow_inverse: true,
            fallback_code: 'keep_fixed',
            provider_order: [],
        };
        const { server, sessionId, calls } = buildTestServer({
            'synthetic.v1.ops.calibrate_feeds': { success: true, policy: defaults, feeds: [] },
        });
        const response = await send(server, sessionId, 'GET', '/api/synthetic/calibration/fx');
        expect(response.statusCode).toBe(200);
        expect(response.json().policy).toEqual({ ...defaults, version: null });
        expect(response.json().coverage.total).toBe(0);
        expect(calls.map((c) => c.subject)).toEqual(['synthetic.v1.ops.calibrate_feeds']);
    });

    it('adds the IR coverage rows to the interest rates class, reading each feed by its run', async () => {
        // The calibration resolves FX spot feeds only, so it answers the IR class with none.
        // The IR feed's start comes from the run the service holds for it.
        const { server, sessionId, calls } = buildTestServer({
            'synthetic.v1.ops.calibrate_feeds': {
                success: true,
                policy: { from_policy_row: false, window_days: 90 },
                feeds: [],
            },
            'synthetic.v1.feed_configs.list': {
                success: true,
                message: '',
                running_feeds: [
                    {
                        source_name: 'synthetic.bloomberg.usdsofr',
                        start: {
                            from_fixing: true,
                            item: '',
                            provider_code: 'bloomberg',
                            vendor_id: '',
                            value: '',
                            inverted: false,
                            fixing_date: null,
                            received_at: null,
                            window_days: 90,
                            used: 1,
                            hourly_spread: null,
                            note: '',
                            dispersion: [],
                        },
                    },
                ],
            },
            'synthetic.v1.ir_curve_generation_configs.list': {
                result: ok,
                ir_curve_generation_configs: [
                    {
                        id: ID,
                        currency_code: 'USD',
                        source_name: 'synthetic.bloomberg.usdsofr',
                        price_source: 'fixing',
                        enabled: true,
                    },
                ],
            },
            'refdata.v1.ir_curve_bootstrap_configs.list': {
                result: ok,
                bootstrap_configs: [
                    {
                        id: OTHER,
                        currency_code: 'USD',
                        name: 'USD-SOFR',
                        output_series_id: COLLECTION,
                    },
                ],
            },
            'synthetic.v1.ops.get_latent_market': {
                success: true,
                message: '',
                as_of: '2026-01-01T00:00:05Z',
                objects: [
                    {
                        name: 'synthetic.bloomberg.usdsofr',
                        kind: 'ir_curve',
                        state: 'running',
                        health: 'red',
                        reason: '',
                        observed_at: '2026-01-01T00:00:00Z',
                    },
                ],
            },
        });
        const response = await send(
            server,
            sessionId,
            'GET',
            '/api/synthetic/calibration/interest_rates',
        );
        expect(response.statusCode).toBe(200);
        expect(response.json().ir_curves).toEqual([
            {
                currency_code: 'USD',
                config_id: ID,
                source_name: 'synthetic.bloomberg.usdsofr',
                provider_code: 'bloomberg',
                bootstrap_config_id: OTHER,
                bootstrap_config_name: 'USD-SOFR',
                latent_health: 'red',
                latent_observed_at: '2026-01-01T00:00:00Z',
                gap: 'latent_red',
                gap_reason: 'A check of the latent curve is red.',
                curves: [
                    {
                        bootstrap_config_id: OTHER,
                        name: 'USD-SOFR',
                        role: 'FUNDING',
                        index_tenor: '',
                        discount_curve_name: '',
                    },
                ],
            },
        ]);
        expect(calls.map((c) => c.subject)).toEqual([
            'synthetic.v1.ops.calibrate_feeds',
            'synthetic.v1.ir_curve_generation_configs.list',
            'refdata.v1.ir_curve_bootstrap_configs.list',
            'synthetic.v1.feed_configs.list',
            'synthetic.v1.ops.get_latent_market',
        ]);
        expect(calls.at(-1)?.body).toEqual({ kind: 'ir_curve' });
    });

    it('leaves the fx answer without IR coverage, and reads no IR config', async () => {
        const { server, sessionId, calls } = buildTestServer({
            'synthetic.v1.ops.calibrate_feeds': {
                success: true,
                policy: { from_policy_row: false, window_days: 90 },
                feeds: [],
            },
        });
        const response = await send(server, sessionId, 'GET', '/api/synthetic/calibration/fx');
        expect(response.statusCode).toBe(200);
        expect(response.json()).not.toHaveProperty('ir_curves');
        expect(calls.map((c) => c.subject)).toEqual(['synthetic.v1.ops.calibrate_feeds']);
    });

    it('resolves only the feed a read names', async () => {
        const defaults = {
            from_policy_row: false,
            window_days: 90,
            variance_window_days: 1826,
            variance_approval_mode: 'manual',
            variance_min_returns: 250,
            variance_require_starts_agree: true,
            variance_min_persistence: 0.8,
            variance_max_persistence: 0.995,
            variance_min_reaction: 0.01,
            allow_inverse: true,
            fallback_code: 'keep_fixed',
            provider_order: [],
        };
        const { server, sessionId, calls } = buildTestServer({
            'synthetic.v1.ops.calibrate_feeds': { success: true, policy: defaults, feeds: [] },
        });
        const response = await send(
            server,
            sessionId,
            'GET',
            `/api/synthetic/calibration/fx?configId=${ID}`,
        );
        expect(response.statusCode).toBe(200);
        expect(calls[0]?.body).toEqual({ asset_class_code: 'fx', config_id: ID, apply: false });
    });

    it('refuses a read that names a feed by anything but its id', async () => {
        const { server, sessionId, calls } = buildTestServer({});
        const response = await send(
            server,
            sessionId,
            'GET',
            '/api/synthetic/calibration/fx?configId=eurusd',
        );
        expect(response.statusCode).toBe(400);
        expect(calls).toEqual([]);
    });

    it('refuses an asset class that is not a code, before any call', async () => {
        const { server, sessionId, calls } = buildTestServer({});
        const response = await send(
            server,
            sessionId,
            'GET',
            '/api/synthetic/calibration/FX%20spot',
        );
        expect(response.statusCode).toBe(400);
        expect(calls).toEqual([]);
    });

    it('passes on the reason a calibration failed', async () => {
        const { server, sessionId } = buildTestServer({
            'synthetic.v1.ops.calibrate_feeds': {
                success: false,
                message: 'A calibration names its asset class.',
                policy: {},
            },
        });
        const response = await send(server, sessionId, 'GET', '/api/synthetic/calibration/fx');
        expect(response.statusCode).toBeGreaterThanOrEqual(400);
        expect(response.body).toContain('A calibration names its asset class.');
    });

    it('calibrates and stores the one feed named, and answers what it wrote', async () => {
        const { server, sessionId, calls } = buildTestServer({
            'synthetic.v1.ops.calibrate_feeds': {
                success: true,
                feeds: [
                    {
                        config_id: ID,
                        source_name: 'synthetic.eurusd',
                        start: { from_fixing: true, item: 'oresmd://fx/EUR?type=fixing&ccy=USD' },
                        running: true,
                        outcome: 'updated',
                        outcome_message: 'Calibrated from the ecb fixing of 2026-10-30.',
                    },
                ],
            },
        });
        const response = await send(
            server,
            sessionId,
            'POST',
            '/api/synthetic/calibration/fx/run',
            {
                configId: ID,
            },
        );
        expect(response.statusCode).toBe(200);
        expect(calls).toEqual([
            {
                subject: 'synthetic.v1.ops.calibrate_feeds',
                body: { asset_class_code: 'fx', config_id: ID, apply: true },
            },
        ]);
        expect(response.json().feeds[0]).toMatchObject({
            running: true,
            outcome: 'updated',
            outcome_message: 'Calibrated from the ecb fixing of 2026-10-30.',
        });
    });

    it('answers not found when the named feed is not in the class', async () => {
        const { server, sessionId } = buildTestServer({
            'synthetic.v1.ops.calibrate_feeds': { success: true, feeds: [] },
        });
        const response = await send(
            server,
            sessionId,
            'POST',
            '/api/synthetic/calibration/fx/run',
            {
                configId: ID,
            },
        );
        expect(response.statusCode).toBe(404);
    });

    it('refuses a run that names a feed by something other than its id, before any call', async () => {
        const { server, sessionId, calls } = buildTestServer({});
        const response = await send(
            server,
            sessionId,
            'POST',
            '/api/synthetic/calibration/fx/run',
            {
                configId: 'eurusd',
            },
        );
        expect(response.statusCode).toBe(400);
        expect(calls).toEqual([]);
    });

    const statedPolicy = {
        intent: INTENT,
        version: 3,
        window_days: 120,
        allow_inverse: true,
        fallback_code: 'keep_fixed',
        provider_order: ['boe', 'imf'],
    };

    const CALIBRATION = '84902b7e-58f4-4127-86cb-129ebedabe95';
    const reviewPath = `/api/synthetic/calibration/variance/${CALIBRATION}/review`;

    it('refuses a variance review outside the system tenant, before any call', async () => {
        const { server, sessionId, calls } = buildTestServer({});
        const response = await send(server, sessionId, 'POST', reviewPath, {
            decision: 'approve',
            reason: 'reviewed',
        });
        expect(response.statusCode).toBe(403);
        expect(calls).toEqual([]);
    });

    it("sends the reviewer's decision and reason, and reports the feeds it re-pointed", async () => {
        const { server, sessionId, calls } = buildTestServer(
            {
                'synthetic.v1.ops.review_variance_calibration': {
                    success: true,
                    message: 'Approved; 2 feed(s) now run it.',
                    state: 'approved',
                    superseded_id: '6a184aa7-58d1-477a-8687-769a27c006de',
                    repointed_feeds: ['synthetic.bloomberg.eurusd', 'synthetic.demo.eurusd'],
                },
            },
            SYSTEM_TENANT,
        );
        const response = await send(server, sessionId, 'POST', reviewPath, {
            decision: 'approve',
            reason: 'Stable across starts; persistence 0.955.',
        });
        expect(response.statusCode).toBe(200);
        expect(calls).toEqual([
            {
                subject: 'synthetic.v1.ops.review_variance_calibration',
                body: {
                    calibration_id: CALIBRATION,
                    decision: 'approve',
                    reason: 'Stable across starts; persistence 0.955.',
                },
            },
        ]);
        expect(response.json()).toMatchObject({
            state: 'approved',
            supersededId: '6a184aa7-58d1-477a-8687-769a27c006de',
            repointedFeeds: ['synthetic.bloomberg.eurusd', 'synthetic.demo.eurusd'],
        });
    });

    it("passes the service's refusal of a review on to the reviewer", async () => {
        const { server, sessionId } = buildTestServer(
            {
                'synthetic.v1.ops.review_variance_calibration': {
                    success: false,
                    refusal: 'decided',
                    message: 'Only a proposed calibration is reviewed; it is approved.',
                },
            },
            SYSTEM_TENANT,
        );
        const response = await send(server, sessionId, 'POST', reviewPath, {
            decision: 'reject',
            reason: 'unstable',
        });
        expect(response.statusCode).toBe(409);
        expect(response.json()).toMatchObject({
            code: 'conflict',
            message: 'Only a proposed calibration is reviewed; it is approved.',
        });
    });

    it('answers a review of a calibration that does not exist with not found', async () => {
        const { server, sessionId } = buildTestServer(
            {
                'synthetic.v1.ops.review_variance_calibration': {
                    success: false,
                    refusal: 'not_found',
                    message: `No variance calibration ${CALIBRATION} exists.`,
                },
            },
            SYSTEM_TENANT,
        );
        const response = await send(server, sessionId, 'POST', reviewPath, {
            decision: 'approve',
            reason: 'reviewed',
        });
        expect(response.statusCode).toBe(404);
        expect(response.json()).toMatchObject({ code: 'not-found' });
    });

    it("keeps a failure the service states no refusal for as the service's own", async () => {
        const { server, sessionId } = buildTestServer(
            {
                'synthetic.v1.ops.review_variance_calibration': {
                    success: false,
                    message: 'The request failed. The service log says why.',
                },
            },
            SYSTEM_TENANT,
        );
        const response = await send(server, sessionId, 'POST', reviewPath, {
            decision: 'approve',
            reason: 'reviewed',
        });
        expect(response.statusCode).not.toBe(409);
        expect(response.statusCode).not.toBe(404);
        expect(response.statusCode).toBeGreaterThanOrEqual(500);
    });

    it('refuses a review that states no reason', async () => {
        const { server, sessionId, calls } = buildTestServer({}, SYSTEM_TENANT);
        const response = await send(server, sessionId, 'POST', reviewPath, {
            decision: 'approve',
            reason: '  ',
        });
        expect(response.statusCode).toBe(400);
        expect(calls).toEqual([]);
    });

    it('refuses a policy change outside the system tenant, before any call', async () => {
        const { server, sessionId, calls } = buildTestServer({});
        const response = await send(
            server,
            sessionId,
            'PUT',
            '/api/synthetic/calibration/fx/policy',
            statedPolicy,
        );
        expect(response.statusCode).toBe(403);
        expect(calls).toEqual([]);
    });

    const ordered = (rungs: readonly [string, string, number, number][]) => ({
        ...policyRows,
        'synthetic.v1.calibration_provider_orders.list': {
            result: ok,
            provider_orders: rungs.map(([id, provider_code, rank, version]) => ({
                id,
                version,
                policy_id: POLICY_ID,
                provider_code,
                rank,
            })),
        },
        'synthetic.v1.calibration_policies.put_many': { result: ok },
        'synthetic.v1.calibration_provider_orders.put_many': { result: ok },
        'synthetic.v1.calibration_provider_orders.delete_many': { result: ok },
    });
    type Change = { write: Record<string, unknown>; precondition: unknown };
    const changesOf = (calls: { subject: string; body: unknown }[], subject: string): Change[] =>
        (calls.find((c) => c.subject === subject)?.body as { changes: Change[] }).changes;

    it('writes the policy against its version, keeping the fields the screen does not edit, and the order from rank 1', async () => {
        const { server, sessionId, calls } = buildTestServer(
            ordered([
                [ID, 'ecb', 1, 1],
                [OTHER, 'boe', 2, 2],
            ]),
            SYSTEM_TENANT,
        );
        const response = await send(
            server,
            sessionId,
            'PUT',
            '/api/synthetic/calibration/fx/policy',
            statedPolicy,
        );
        expect(response.statusCode).toBe(204);

        expect(changesOf(calls, 'synthetic.v1.calibration_policies.put_many')).toEqual([
            {
                write: {
                    id: POLICY_ID,
                    asset_class_code: 'fx',
                    window_days: 120,
                    variance_window_days: 730,
                    variance_approval_mode: 'auto',
                    variance_min_returns: 300,
                    variance_require_starts_agree: false,
                    variance_min_persistence: 0.85,
                    variance_max_persistence: 0.99,
                    variance_min_reaction: 0.02,
                    allow_inverse: true,
                    fallback_code: 'keep_fixed',
                },
                precondition: { kind: 'must_match_version', version: 3 },
            },
        ]);
        const removed = calls.find(
            (c) => c.subject === 'synthetic.v1.calibration_provider_orders.delete_many',
        );
        expect(removed?.body).toMatchObject({
            removals: [{ key: { id: ID } }, { key: { id: OTHER } }],
        });
        const rungs = changesOf(calls, 'synthetic.v1.calibration_provider_orders.put_many');
        expect(rungs.map((c) => [c.write['provider_code'], c.write['rank']])).toEqual([
            ['boe', 1],
            ['imf', 2],
        ]);
        expect(
            rungs.every((c) => (c.precondition as { kind: string }).kind === 'must_not_exist'),
        ).toBe(true);
    });

    it('swaps two providers by rewriting the order, never by moving a rank in place', async () => {
        const { server, sessionId, calls } = buildTestServer(
            ordered([
                [ID, 'ecb', 1, 1],
                [OTHER, 'imf', 2, 1],
            ]),
            SYSTEM_TENANT,
        );
        const response = await send(
            server,
            sessionId,
            'PUT',
            '/api/synthetic/calibration/fx/policy',
            {
                ...statedPolicy,
                provider_order: ['imf', 'ecb'],
            },
        );
        expect(response.statusCode).toBe(204);
        const subjects = calls.map((c) => c.subject);
        expect(
            subjects.indexOf('synthetic.v1.calibration_provider_orders.delete_many'),
        ).toBeLessThan(subjects.indexOf('synthetic.v1.calibration_provider_orders.put_many'));
        const removed = calls.find(
            (c) => c.subject === 'synthetic.v1.calibration_provider_orders.delete_many',
        );
        expect(removed?.body).toMatchObject({
            removals: [{ key: { id: ID } }, { key: { id: OTHER } }],
        });
        const rungs = changesOf(calls, 'synthetic.v1.calibration_provider_orders.put_many');
        expect(rungs.map((c) => [c.write['provider_code'], c.write['rank']])).toEqual([
            ['imf', 1],
            ['ecb', 2],
        ]);
    });

    it('writes no order when the order is the one stored', async () => {
        const { server, sessionId, calls } = buildTestServer(
            ordered([
                [ID, 'boe', 1, 1],
                [OTHER, 'imf', 2, 1],
            ]),
            SYSTEM_TENANT,
        );
        const response = await send(
            server,
            sessionId,
            'PUT',
            '/api/synthetic/calibration/fx/policy',
            statedPolicy,
        );
        expect(response.statusCode).toBe(204);
        expect(calls.map((c) => c.subject)).not.toContain(
            'synthetic.v1.calibration_provider_orders.put_many',
        );
        expect(calls.map((c) => c.subject)).not.toContain(
            'synthetic.v1.calibration_provider_orders.delete_many',
        );
    });

    it('refuses a provider order that names a provider twice', async () => {
        const { server, sessionId, calls } = buildTestServer({}, SYSTEM_TENANT);
        const response = await send(
            server,
            sessionId,
            'PUT',
            '/api/synthetic/calibration/fx/policy',
            {
                ...statedPolicy,
                provider_order: ['ecb', 'ecb'],
            },
        );
        expect(response.statusCode).toBe(400);
        expect(calls).toEqual([]);
    });

    it('pins one candidate on a feed in place of the items it named', async () => {
        const { server, sessionId, calls } = buildTestServer({
            'synthetic.v1.fx_spot_fixing_items.list': {
                result: ok,
                fx_spot_fixing_items: [{ id: OTHER, version: 1 }],
            },
            'synthetic.v1.fx_spot_fixing_items.delete_many': { result: ok },
            'synthetic.v1.fx_spot_fixing_items.put_many': { result: ok },
        });
        const response = await send(
            server,
            sessionId,
            'PUT',
            `/api/synthetic/calibration/feeds/${ID}/pin`,
            {
                intent: INTENT,
                item: 'oresmd://fx/EUR?type=fixing&ccy=USD',
                provider_code: 'ecb',
                window_days: 90,
            },
        );
        expect(response.statusCode).toBe(204);
        expect(calls.map((c) => c.subject)).toEqual([
            'synthetic.v1.fx_spot_fixing_items.list',
            'synthetic.v1.fx_spot_fixing_items.delete_many',
            'synthetic.v1.fx_spot_fixing_items.put_many',
        ]);
        expect(calls[2]?.body).toMatchObject({
            changes: [
                {
                    write: {
                        fx_spot_config_id: ID,
                        rank: 1,
                        item: 'oresmd://fx/EUR?type=fixing&ccy=USD',
                        provider_code: 'ecb',
                        policy: 'latest_on_or_before_clock',
                        window_days: 90,
                    },
                    precondition: { kind: 'must_not_exist', version: null },
                },
            ],
        });
    });

    it('refuses to pin an item that is not an FX fixing, before any call', async () => {
        const { server, sessionId, calls } = buildTestServer({});
        const response = await send(
            server,
            sessionId,
            'PUT',
            `/api/synthetic/calibration/feeds/${ID}/pin`,
            {
                intent: INTENT,
                item: 'oresmd://fx/EUR?type=fixing_other&ccy=USD',
                provider_code: 'ecb',
                window_days: 90,
            },
        );
        expect(response.statusCode).toBe(400);
        expect(calls).toEqual([]);
    });

    it('clears a pin so the feed derives its candidates again', async () => {
        const { server, sessionId, calls } = buildTestServer({
            'synthetic.v1.fx_spot_fixing_items.list': { result: ok, fx_spot_fixing_items: [] },
        });
        const response = await send(
            server,
            sessionId,
            'DELETE',
            `/api/synthetic/calibration/feeds/${ID}/pin`,
            {
                intent: INTENT,
            },
        );
        expect(response.statusCode).toBe(204);
        expect(calls.map((c) => c.subject)).toEqual(['synthetic.v1.fx_spot_fixing_items.list']);
    });

    it('returns a class to automatic by removing its order and its policy', async () => {
        const { server, sessionId, calls } = buildTestServer(
            {
                ...policyRows,
                'synthetic.v1.calibration_provider_orders.list': {
                    result: ok,
                    provider_orders: [
                        { id: ID, version: 1, policy_id: POLICY_ID, provider_code: 'ecb', rank: 0 },
                    ],
                },
                'synthetic.v1.calibration_provider_orders.delete_many': { result: ok },
                'synthetic.v1.calibration_policies.delete': { result: ok },
            },
            SYSTEM_TENANT,
        );
        const response = await send(
            server,
            sessionId,
            'DELETE',
            '/api/synthetic/calibration/fx/policy',
            {
                intent: INTENT,
            },
        );
        expect(response.statusCode).toBe(204);
        expect(calls.map((c) => c.subject)).toEqual([
            'synthetic.v1.calibration_policies.list',
            'synthetic.v1.calibration_provider_orders.list',
            'synthetic.v1.calibration_provider_orders.delete_many',
            'synthetic.v1.calibration_policies.delete',
        ]);
        expect(calls[3]?.body).toMatchObject({
            removal: {
                key: { id: POLICY_ID },
                precondition: { kind: 'must_match_version', version: 3 },
            },
        });
    });
});

describe('synthetic writes', () => {
    it('saves a reordered mixture in one call, each row claiming the version read', async () => {
        const { server, sessionId, calls } = buildTestServer({
            'synthetic.v1.gmm_components.put_many': {
                result: ok,
                gmm_components: [
                    { ...COMPONENT, version: 4 },
                    { ...COMPONENT, id: OTHER, version: 1 },
                ],
            },
        });
        const response = await send(server, sessionId, 'PUT', '/api/synthetic/gmm-components', {
            intent: INTENT,
            changes: [
                { write: COMPONENT, version: 3 },
                { write: { ...COMPONENT, id: OTHER, component_index: 1 }, version: null },
            ],
        });
        expect(response.statusCode).toBe(200);
        expect(response.json().rows).toHaveLength(2);
        expect(calls).toHaveLength(1);
        expect(calls[0]?.body).toEqual({
            changes: [
                { write: COMPONENT, precondition: { kind: 'must_match_version', version: 3 } },
                {
                    write: { ...COMPONENT, id: OTHER, component_index: 1 },
                    precondition: { kind: 'must_not_exist', version: null },
                },
            ],
            intent: INTENT,
        });
    });

    it('refuses a malformed row with 400 before it reaches the server', async () => {
        const { server, sessionId, calls } = buildTestServer({});
        const response = await send(server, sessionId, 'PUT', '/api/synthetic/gmm-components', {
            intent: INTENT,
            changes: [{ write: { ...COMPONENT, weight: 'heavy' }, version: null }],
        });
        expect(response.statusCode).toBe(400);
        expect(calls).toHaveLength(0);
    });

    it("refuses a write that states its party, which is the session's", async () => {
        const { server, sessionId, calls } = buildTestServer({});
        const response = await send(server, sessionId, 'PUT', '/api/synthetic/gmm-components', {
            intent: INTENT,
            changes: [
                {
                    write: { ...COMPONENT, party_id: '77777777-7777-4777-8777-777777777777' },
                    version: null,
                },
            ],
        });
        expect(response.statusCode).toBe(400);
        expect(calls).toHaveLength(0);
    });

    it('answers 409 when a row moved on since it was read', async () => {
        const { server, sessionId } = buildTestServer({
            'synthetic.v1.gmm_components.put_many': {
                result: { outcome: 'conflict', code: '', message: '' },
            },
        });
        const response = await send(server, sessionId, 'PUT', '/api/synthetic/gmm-components', {
            intent: INTENT,
            changes: [{ write: COMPONENT, version: 3 }],
        });
        expect(response.statusCode).toBe(409);
        expect(response.json().message).toContain('Reload');
    });

    it('refuses a write to a parameter definition with 403 and says why', async () => {
        const { server, sessionId, calls } = buildTestServer({});
        const response = await send(
            server,
            sessionId,
            'PUT',
            '/api/synthetic/parameter-definitions',
            {
                intent: INTENT,
                changes: [{ write: { id: ID }, version: null }],
            },
        );
        expect(response.statusCode).toBe(403);
        expect(response.json().message).toContain('name alone');
        expect(calls).toHaveLength(0);
    });

    it('removes one row with the version it read', async () => {
        const { server, sessionId, calls } = buildTestServer({
            'synthetic.v1.ir_curve_template_entries.delete': { result: ok },
        });
        const response = await send(
            server,
            sessionId,
            'DELETE',
            '/api/synthetic/ir-template-entries',
            {
                intent: INTENT,
                removals: [{ key: ID, version: 2 }],
            },
        );
        expect(response.statusCode).toBe(204);
        expect(calls[0]?.body).toEqual({
            removal: { key: { id: ID }, precondition: { kind: 'must_match_version', version: 2 } },
            intent: INTENT,
        });
    });

    it('refuses a tenant session a write to the shared process type catalogue', async () => {
        const { server, sessionId, calls } = buildTestServer({});
        const catalogue = await send(server, sessionId, 'GET', '/api/synthetic');
        const types = (catalogue.json().resources as { key: string; writable: boolean }[]).find(
            (resource) => resource.key === 'process-types',
        );
        expect(types?.writable).toBe(false);
        const response = await send(server, sessionId, 'PUT', '/api/synthetic/process-types', {
            intent: INTENT,
            changes: [
                {
                    write: { code: 'vasicek', name: 'Vasicek', description: '', display_order: 1 },
                    version: 1,
                },
            ],
        });
        expect(response.statusCode).toBe(403);
        expect(response.json().message).toContain('only the system tenant');
        expect(calls).toHaveLength(0);
    });

    it('removes a process type by its code from a system session', async () => {
        const { server, sessionId, calls } = buildTestServer(
            { 'synthetic.v1.yield_curve_process_types.delete': { result: ok } },
            SYSTEM_TENANT,
        );
        const response = await send(server, sessionId, 'DELETE', '/api/synthetic/process-types', {
            intent: INTENT,
            removals: [{ key: 'vasicek' }],
        });
        expect(response.statusCode).toBe(204);
        expect(calls[0]?.body).toMatchObject({
            removal: { key: { code: 'vasicek' }, precondition: { kind: 'any', version: null } },
        });
    });

    const VOL_FEED = {
        id: ID,
        config_id: OTHER,
        base_currency_code: 'EUR',
        quote_currency_code: 'USD',
        source_name: 'synthetic.latent.fx.fx_vol_surface.eurusd',
        ticks_per_hour: 12,
        enabled: true,
        auto_start: true,
        folder_id: null,
        asset_class_code: 'fx',
        arrival_mode: 'periodic',
        branching_ratio: 0,
        decay: 1,
        sensitivity: 1,
        skew_reversion: 2,
        skew_volatility: 0.3,
        curvature_reversion: 2,
        curvature_volatility: 0.3,
        spot_skew_correlation: -0.5,
        segment_correlation: 0.9,
        start_skew: -0.1,
        start_curvature: 0.8,
        spot_oresmd_uri: 'oresmd://fx/EUR?type=quote&instrument=fx_spot&quote=rate&ccy=USD',
        spot_provider_code: 'bloomberg',
        base_curve_name: 'synthetic.bloomberg.ir.yield_curve.estr.eur',
        quote_curve_name: 'synthetic.bloomberg.ir.yield_curve.sofr.usd',
    };

    it('saves a vol surface feed from a system session', async () => {
        const { server, sessionId, calls } = buildTestServer(
            {
                'synthetic.v1.fx_vol_surface_feeds.put_many': {
                    result: ok,
                    fx_vol_surface_feeds: [{ ...VOL_FEED, version: 4 }],
                },
            },
            SYSTEM_TENANT,
        );
        const response = await send(
            server,
            sessionId,
            'PUT',
            '/api/synthetic/fx-vol-surface-feeds',
            {
                intent: INTENT,
                changes: [{ write: { ...VOL_FEED, start_skew: -0.2 }, version: 3 }],
            },
        );
        expect(response.statusCode).toBe(200);
        expect(calls[0]?.body).toMatchObject({
            changes: [
                {
                    write: {
                        start_skew: -0.2,
                        start_curvature: 0.8,
                        spot_oresmd_uri:
                            'oresmd://fx/EUR?type=quote&instrument=fx_spot&quote=rate&ccy=USD',
                        spot_provider_code: 'bloomberg',
                    },
                    precondition: { kind: 'must_match_version', version: 3 },
                },
            ],
        });
    });

    it('refuses a vol surface curvature outside the bound gamma at one half sets', async () => {
        const { server, sessionId, calls } = buildTestServer({}, SYSTEM_TENANT);
        const response = await send(
            server,
            sessionId,
            'PUT',
            '/api/synthetic/fx-vol-surface-feeds',
            {
                intent: INTENT,
                changes: [{ write: { ...VOL_FEED, start_curvature: 1.5 }, version: 3 }],
            },
        );
        expect(response.statusCode).toBe(400);
        expect(calls).toHaveLength(0);
    });

    it('refuses a vol surface whose spot is not an FX spot URI', async () => {
        const { server, sessionId, calls } = buildTestServer({}, SYSTEM_TENANT);
        const response = await send(
            server,
            sessionId,
            'PUT',
            '/api/synthetic/fx-vol-surface-feeds',
            {
                intent: INTENT,
                changes: [
                    {
                        write: { ...VOL_FEED, spot_oresmd_uri: 'synthetic.bloomberg.eurusd' },
                        version: 3,
                    },
                ],
            },
        );
        expect(response.statusCode).toBe(400);
        expect(calls).toHaveLength(0);
    });

    it('refuses a tenant session a write to a vol surface feed', async () => {
        const { server, sessionId, calls } = buildTestServer({});
        const response = await send(
            server,
            sessionId,
            'PUT',
            '/api/synthetic/fx-vol-surface-feeds',
            {
                intent: INTENT,
                changes: [{ write: VOL_FEED, version: 3 }],
            },
        );
        expect(response.statusCode).toBe(403);
        expect(calls).toHaveLength(0);
    });

    it('removes many rows unconditionally in one call', async () => {
        const { server, sessionId, calls } = buildTestServer({
            'synthetic.v1.gmm_components.delete_many': { result: ok },
        });
        const response = await send(server, sessionId, 'DELETE', '/api/synthetic/gmm-components', {
            intent: INTENT,
            removals: [{ key: ID }, { key: OTHER }],
        });
        expect(response.statusCode).toBe(204);
        expect(calls).toHaveLength(1);
        expect(calls[0]?.body).toEqual({
            removals: [
                { key: { id: ID }, precondition: { kind: 'any', version: null } },
                { key: { id: OTHER }, precondition: { kind: 'any', version: null } },
            ],
            intent: INTENT,
        });
    });

    it('refuses a save that names one row twice before it reaches the server', async () => {
        const { server, sessionId, calls } = buildTestServer({});
        const response = await send(server, sessionId, 'PUT', '/api/synthetic/gmm-components', {
            intent: INTENT,
            changes: [
                { write: COMPONENT, version: 3 },
                { write: { ...COMPONENT, weight: 0.2 }, version: 3 },
            ],
        });
        expect(response.statusCode).toBe(400);
        expect(response.json().message).toContain('names each row once');
        expect(calls).toHaveLength(0);
    });

    it('refuses a removal that names one row twice before it reaches the server', async () => {
        const { server, sessionId, calls } = buildTestServer({});
        const response = await send(server, sessionId, 'DELETE', '/api/synthetic/gmm-components', {
            intent: INTENT,
            removals: [{ key: ID }, { key: ID }],
        });
        expect(response.statusCode).toBe(400);
        expect(calls).toHaveLength(0);
    });

    it('refuses a batch removal that names a version, since the server cannot check it', async () => {
        const { server, sessionId, calls } = buildTestServer({});
        const response = await send(server, sessionId, 'DELETE', '/api/synthetic/gmm-components', {
            intent: INTENT,
            removals: [{ key: ID, version: 1 }, { key: OTHER }],
        });
        expect(response.statusCode).toBe(400);
        expect(calls).toHaveLength(0);
    });
});

describe('synthetic operations', () => {
    it('keeps the ticks of a feed the service publishes and serves the newest ones', async () => {
        const replies: Record<string, unknown> = {
            'synthetic.v1.feed_configs.list': {
                success: true,
                running_feeds: [
                    {
                        source_name: 'live.eurusd',
                        watch_subjects: [
                            'marketdata.v1.ops.market_tick.bloomberg.*.fx_spot.eurusd.*',
                        ],
                    },
                ],
            },
            'synthetic.v1.fx_spot_generation_configs.list': {
                result: ok,
                fx_spot_generation_configs: [{ id: ID, source_name: 'live.eurusd' }],
            },
        };
        const { server, sessionId, publish } = buildTestServer(replies);
        await send(server, sessionId, 'GET', `/api/synthetic/feeds/${ID}/ticks`);

        const subject = 'marketdata.v1.ops.market_tick.bloomberg.*.fx_spot.eurusd.*';
        publish(subject, { value: '1.1', observation_time: '2026-10-11T09:00:00Z' });
        publish(subject, { value: 'not a price', observation_time: '2026-10-11T09:00:30Z' });
        publish(subject, { value: '1.2', observation_time: '2026-10-11T09:01:00Z' });
        publish(subject, { value: '1.3', observation_time: '2026-10-11T09:02:00Z' });

        const response = await send(
            server,
            sessionId,
            'GET',
            `/api/synthetic/feeds/${ID}/ticks?limit=2`,
        );
        expect(response.json()).toEqual({
            sourceName: 'live.eurusd',
            ticks: [
                { at: '2026-10-11T09:01:00Z', value: 1.2, uri: '' },
                { at: '2026-10-11T09:02:00Z', value: 1.3, uri: '' },
            ],
        });
    });

    it('keeps the ticks it heard when the service stops publishing the feed', async () => {
        const replies: Record<string, unknown> = {
            'synthetic.v1.feed_configs.list': {
                success: true,
                running_feeds: [
                    {
                        source_name: 'live.eurusd',
                        watch_subjects: [
                            'marketdata.v1.ops.market_tick.bloomberg.*.fx_spot.eurusd.*',
                        ],
                    },
                ],
            },
            'synthetic.v1.fx_spot_generation_configs.list': {
                result: ok,
                fx_spot_generation_configs: [{ id: ID, source_name: 'live.eurusd' }],
            },
        };
        const { server, sessionId, publish } = buildTestServer(replies);
        const subject = 'marketdata.v1.ops.market_tick.bloomberg.*.fx_spot.eurusd.*';
        await send(server, sessionId, 'GET', `/api/synthetic/feeds/${ID}/ticks`);
        publish(subject, { value: '1.1', observation_time: '2026-10-11T09:00:00Z' });

        replies['synthetic.v1.feed_configs.list'] = { success: true, running_feeds: [] };
        const read = await send(server, sessionId, 'GET', `/api/synthetic/feeds/${ID}/ticks`);
        expect(read.json().ticks).toEqual([{ at: '2026-10-11T09:00:00Z', value: 1.1, uri: '' }]);
    });

    it('hears a feed that does not run on nothing, and its tab stays empty', async () => {
        const { server, sessionId, publish } = buildTestServer({
            'synthetic.v1.feed_configs.list': { success: true, running_feeds: [] },
            'synthetic.v1.fx_spot_generation_configs.list': {
                result: ok,
                fx_spot_generation_configs: [{ id: ID, source_name: 'live.eurusd' }],
            },
        });
        await send(server, sessionId, 'GET', `/api/synthetic/feeds/${ID}/ticks`);
        publish('marketdata.v1.ops.market_tick.bloomberg.*.fx_spot.eurusd.*', {
            value: '1.1',
            observation_time: '2026-10-11T09:00:00Z',
        });
        const response = await send(server, sessionId, 'GET', `/api/synthetic/feeds/${ID}/ticks`);
        expect(response.json().ticks).toEqual([]);
    });

    it('answers 404 for the ticks of a feed the session cannot read', async () => {
        const { server, sessionId } = buildTestServer({
            'synthetic.v1.fx_spot_generation_configs.list': {
                result: ok,
                fx_spot_generation_configs: [],
            },
        });
        const response = await send(server, sessionId, 'GET', `/api/synthetic/feeds/${ID}/ticks`);
        expect(response.statusCode).toBe(404);
    });

    it('serves the ticks of an IR curve feed with the pillar each one is a value of', async () => {
        const replies: Record<string, unknown> = {
            'synthetic.v1.feed_configs.list': {
                success: true,
                running_feeds: [
                    {
                        source_name: 'live.usdsofr',
                        watch_subjects: [
                            'marketdata.v1.ops.market_tick.bloomberg.*.ir_swap.usdsofr.*',
                        ],
                    },
                ],
            },
            'synthetic.v1.ir_curve_generation_configs.list': {
                result: ok,
                ir_curve_generation_configs: [{ id: ID, source_name: 'live.usdsofr' }],
            },
        };
        const { server, sessionId, publish, calls } = buildTestServer(replies);
        await send(
            server,
            sessionId,
            'GET',
            `/api/synthetic/feeds/${ID}/ticks?resource=ir-curve-feeds`,
        );
        const pillar = (end: string): string =>
            `oresmd://ir/USD?type=quote&instrument=ir_swap&quote=rate&fwd_start=0D&tenor=1D&term=${end}`;

        const subject = 'marketdata.v1.ops.market_tick.bloomberg.*.ir_swap.usdsofr.*';
        publish(subject, {
            value: '0.04',
            observation_time: '2026-10-11T09:00:00Z',
            oresmd_uri: pillar('30D'),
        });
        publish(subject, {
            value: '0.045',
            observation_time: '2026-10-11T09:00:00Z',
            oresmd_uri: pillar('1826D'),
        });

        const response = await send(
            server,
            sessionId,
            'GET',
            `/api/synthetic/feeds/${ID}/ticks?resource=ir-curve-feeds`,
        );
        expect(response.statusCode).toBe(200);
        expect(response.json().ticks).toEqual([
            { at: '2026-10-11T09:00:00Z', value: 0.04, uri: pillar('30D') },
            { at: '2026-10-11T09:00:00Z', value: 0.045, uri: pillar('1826D') },
        ]);
        // The kind is named, so the feed is read through it alone: no FX read is made.
        expect(calls.map((call) => call.subject)).not.toContain(
            'synthetic.v1.fx_spot_generation_configs.list',
        );
    });

    it('reads a curve feed for a person who may read curve feeds and not FX feeds', async () => {
        const { server, sessionId } = buildTestServer({
            'synthetic.v1.feed_configs.list': { success: true, running_feeds: [] },
            'synthetic.v1.fx_spot_generation_configs.list': {
                result: { outcome: 'permission_denied', message: 'No FX feeds for you.' },
            },
            'synthetic.v1.ir_curve_generation_configs.list': {
                result: ok,
                ir_curve_generation_configs: [{ id: ID, source_name: 'live.usdsofr' }],
            },
        });
        const response = await send(
            server,
            sessionId,
            'GET',
            `/api/synthetic/feeds/${ID}/ticks?resource=ir-curve-feeds`,
        );
        expect(response.statusCode).toBe(200);
        expect(response.json().sourceName).toBe('live.usdsofr');
    });

    it('refuses a ticks read of a resource that is not a feed', async () => {
        const { server, sessionId, calls } = buildTestServer({});
        const response = await send(
            server,
            sessionId,
            'GET',
            `/api/synthetic/feeds/${ID}/ticks?resource=folders`,
        );
        expect(response.statusCode).toBe(400);
        expect(calls).toHaveLength(0);
    });

    it('answers 409 with the server words when a feed start is refused', async () => {
        const { server, sessionId, calls } = buildTestServer({
            'synthetic.v1.ops.start_feed': {
                success: false,
                message: 'The binding collides with Realistic 2026.',
            },
        });
        const response = await send(server, sessionId, 'POST', `/api/synthetic/feeds/${ID}/start`);
        expect(response.statusCode).toBe(409);
        expect(response.json().message).toBe('The binding collides with Realistic 2026.');
        expect(calls[0]?.body).toEqual({ config_id: ID });
    });

    it('stops a feed by its config id', async () => {
        const { server, sessionId, calls } = buildTestServer({
            'synthetic.v1.ops.stop_feed': { success: true, message: 'Stopped.' },
        });
        const response = await send(server, sessionId, 'POST', `/api/synthetic/feeds/${ID}/stop`);
        expect(response.statusCode).toBe(200);
        expect(calls[0]?.body).toEqual({ config_id: ID, source_name: '' });
    });

    it('lists the simulated sources with what each runs and holds', async () => {
        const { server, sessionId } = buildTestServer({
            'synthetic.v1.simulated_sources.list': {
                success: true,
                message: '',
                sources: [
                    {
                        source_name: 'bloomberg-a',
                        provider_code: 'bloomberg',
                        stopped: false,
                        served_feeds: 26,
                        held_surfaces: 14,
                        surfaces_only_held_here: 3,
                    },
                ],
            },
        });
        const response = await send(server, sessionId, 'GET', '/api/synthetic/simulated-sources');
        expect(response.statusCode).toBe(200);
        expect(response.json().sources[0]).toMatchObject({
            source_name: 'bloomberg-a',
            held_surfaces: 14,
            surfaces_only_held_here: 3,
        });
    });

    it('stops a simulated source with the reason the person gave', async () => {
        const { server, sessionId, calls } = buildTestServer({
            'synthetic.v1.ops.stop_feed_node': {
                success: true,
                message: 'Stopped bloomberg-a',
            },
        });
        const response = await send(
            server,
            sessionId,
            'POST',
            '/api/synthetic/feed-nodes/bloomberg-a/stop',
            { reason_code: 'common.other', commentary: 'Quiet the vendor for a demo.' },
        );
        expect(response.statusCode).toBe(200);
        expect(calls[0]?.body).toEqual({
            node_name: 'bloomberg-a',
            reason_code: 'common.other',
            commentary: 'Quiet the vendor for a demo.',
        });
    });

    it('refuses a stop that gives no reason, before it reaches the service', async () => {
        const { server, sessionId, calls } = buildTestServer({});
        const response = await send(
            server,
            sessionId,
            'POST',
            '/api/synthetic/feed-nodes/bloomberg-a/stop',
            {},
        );
        expect(response.statusCode).toBe(400);
        expect(calls).toHaveLength(0);
    });

    it('reads the feed graph around one node', async () => {
        const { server, sessionId, calls } = buildTestServer({
            'synthetic.v1.feed_graph.get': {
                success: true,
                nodes: [
                    {
                        name: 'synthetic.ice.fx.fx_option.audusd',
                        kind: 'view',
                        provider_code: 'ice',
                        state: 'starved',
                        reason: 'synthetic.latent.fx.fx_vol_surface.audusd is stopped',
                        cause: 'synthetic.latent.fx.fx_vol_surface.audusd',
                    },
                ],
                edges: [
                    {
                        node: 'synthetic.ice.fx.fx_option.audusd',
                        input: 'synthetic.latent.fx.fx_vol_surface.audusd',
                        role: 'surface',
                    },
                ],
            },
        });
        const response = await send(
            server,
            sessionId,
            'GET',
            '/api/synthetic/feed-graph?node=synthetic.ice.fx.fx_option.audusd',
        );
        expect(response.statusCode).toBe(200);
        expect(calls[0]?.body).toEqual({ node_name: 'synthetic.ice.fx.fx_option.audusd' });
        const body = response.json() as { nodes: { state: string; cause: string }[] };
        expect(body.nodes[0]?.state).toBe('starved');
        expect(body.nodes[0]?.cause).toBe('synthetic.latent.fx.fx_vol_surface.audusd');
    });

    it('stops a vendor view by its name', async () => {
        const { server, sessionId, calls } = buildTestServer({
            'synthetic.v1.ops.stop_feed_node': {
                success: true,
                message: 'Stopped synthetic.ice.fx.fx_option.audusd',
            },
        });
        const response = await send(
            server,
            sessionId,
            'POST',
            '/api/synthetic/feed-nodes/synthetic.ice.fx.fx_option.audusd/stop',
            { reason_code: 'common.other', commentary: 'Quiet one vendor.' },
        );
        expect(response.statusCode).toBe(200);
        expect(calls[0]?.body).toMatchObject({ node_name: 'synthetic.ice.fx.fx_option.audusd' });
    });

    it('starts a stopped simulated source', async () => {
        const { server, sessionId, calls } = buildTestServer({
            'synthetic.v1.ops.start_feed_node': {
                success: true,
                message: 'Started bloomberg-a',
            },
        });
        const response = await send(
            server,
            sessionId,
            'POST',
            '/api/synthetic/feed-nodes/bloomberg-a/start',
        );
        expect(response.statusCode).toBe(200);
        expect(calls[0]?.body).toEqual({ node_name: 'bloomberg-a' });
    });

    it('starts a folder and reports the counts by kind', async () => {
        const { server, sessionId } = buildTestServer({
            'marketdata.v1.ops.start_feeds_under_folder': {
                success: true,
                message: '',
                started: 3,
                already_running: 1,
                skipped: 2,
                by_kind: { fx: { started: 3, already_running: 1, skipped: 0 } },
            },
        });
        const response = await send(
            server,
            sessionId,
            'POST',
            `/api/synthetic/folders/${COLLECTION}/start`,
        );
        expect(response.json()).toMatchObject({
            started: 3,
            alreadyRunning: 1,
            skipped: 2,
            byKind: { fx: { started: 3, already_running: 1, skipped: 0 } },
        });
    });

    it('stops a folder and reports the count', async () => {
        const { server, sessionId } = buildTestServer({
            'marketdata.v1.ops.stop_feeds_under_folder': {
                success: true,
                message: '',
                stopped: 4,
                stopped_by_kind: { fx: 4 },
            },
        });
        const response = await send(
            server,
            sessionId,
            'POST',
            `/api/synthetic/folders/${COLLECTION}/stop`,
        );
        expect(response.json()).toMatchObject({ stopped: 4, byKind: { fx: 4 } });
    });

    it('simulates FX paths from the mixture on the screen', async () => {
        const { server, sessionId, calls } = buildTestServer({
            'synthetic.v1.ops.simulate_fx_spot_paths': {
                success: true,
                message: '',
                paths: [[1.1, 1.11]],
            },
        });
        const request = {
            gmm_means: [0],
            gmm_stdevs: [0.01],
            gmm_weights: [1],
            process_type: 'geometric',
            initial_price: 1.1,
            num_ticks: 2,
            num_paths: 1,
            seed: 42,
        };
        const response = await send(
            server,
            sessionId,
            'POST',
            '/api/synthetic/simulate/fx',
            request,
        );
        expect(response.json()).toEqual({ paths: [[1.1, 1.11]] });
        expect(calls[0]?.body).toEqual(request);
    });

    it('refuses a mixture whose arrays differ in length before it reaches the server', async () => {
        const { server, sessionId, calls } = buildTestServer({});
        const response = await send(server, sessionId, 'POST', '/api/synthetic/simulate/fx', {
            gmm_means: [0, 0],
            gmm_stdevs: [0.01],
            gmm_weights: [1],
            process_type: 'geometric',
            initial_price: 1.1,
            num_ticks: 2,
            num_paths: 1,
            seed: 42,
        });
        expect(response.statusCode).toBe(400);
        expect(calls).toHaveLength(0);
    });

    it('converts a mixture to another engine through the synthetic service', async () => {
        const { server, sessionId, calls } = buildTestServer({
            'synthetic.v1.ops.convert_fx_mixture': {
                success: true,
                message: '',
                gmm_means: [0],
                gmm_stdevs: [0.001],
                gmm_weights: [0.046],
            },
        });
        const body = {
            gmm_means: [0, 0],
            gmm_stdevs: [0.0005, 0.002],
            gmm_weights: [0.95, 0.05],
            from_process_type: 'geometric',
            to_process_type: 'ornstein_uhlenbeck',
            initial_price: 2,
            ticks_per_hour: 60,
        };
        const response = await send(server, sessionId, 'POST', '/api/synthetic/convert/fx', body);
        expect(response.statusCode).toBe(200);
        expect(response.json()).toEqual({
            gmm_means: [0],
            gmm_stdevs: [0.001],
            gmm_weights: [0.046],
        });
        expect(calls[0]?.body).toEqual(body);
    });

    it('refuses a conversion to an engine it does not know before it reaches the server', async () => {
        const { server, sessionId, calls } = buildTestServer({});
        const response = await send(server, sessionId, 'POST', '/api/synthetic/convert/fx', {
            gmm_means: [0],
            gmm_stdevs: [0.001],
            gmm_weights: [1],
            from_process_type: 'geometric',
            to_process_type: 'jump',
            initial_price: 2,
            ticks_per_hour: 60,
        });
        expect(response.statusCode).toBe(400);
        expect(calls).toEqual([]);
    });

    it('reads the children of a folder with the feeds under each', async () => {
        const folder = {
            id: 'f1',
            parent_id: '',
            name: 'Synthetic',
            kind: 'root',
            provider_code: '',
            fx_feeds: 26,
            ir_feeds: 33,
            has_children: true,
        };
        const { server, sessionId, calls } = buildTestServer({
            'synthetic.v1.ops.list_feed_folders': { success: true, message: '', folders: [folder] },
        });
        const response = await send(
            server,
            sessionId,
            'GET',
            '/api/synthetic/feed-folders?parent=f0',
        );
        expect(response.statusCode).toBe(200);
        expect(response.json()).toEqual({ folders: [folder] });
        expect(calls[0]?.body).toEqual({ parent_id: 'f0' });
    });

    it('answers the latent objects of one kind as the generator grades them', async () => {
        const object = {
            name: 'synthetic.fx.eurusd',
            kind: 'fx_spot',
            state: 'running',
            health: 'amber',
            reason: '',
            observed_at: '2026-12-08T19:00:00Z',
            watched_since: '2026-12-08T18:00:00Z',
            values: [{ label: 'spot', value: 1.16 }],
            views: [],
            checks: [
                { code: 'inputs', grade: 'green', reason: '', where: [] },
                {
                    code: 'motion',
                    grade: 'amber',
                    reason: 'It did not move over its last 5 samples',
                    where: [],
                },
            ],
            changes: [
                {
                    at: '2026-12-08T18:59:00Z',
                    code: 'motion',
                    grade: 'amber',
                    reason: 'It did not move over its last 5 samples',
                    from: 'green',
                },
            ],
        };
        const { server, sessionId, calls } = buildTestServer({
            'synthetic.v1.ops.get_latent_market': {
                success: true,
                message: '',
                as_of: '2026-12-08T19:00:05Z',
                objects: [object],
            },
        });
        const response = await send(
            server,
            sessionId,
            'GET',
            '/api/synthetic/latent-market?kind=fx_spot',
        );
        expect(response.statusCode).toBe(200);
        expect(response.json()).toEqual({ asOf: '2026-12-08T19:00:05Z', objects: [object] });
        expect(calls[0]?.body).toEqual({ kind: 'fx_spot' });
    });

    it('refuses a kind of latent object it does not know', async () => {
        const { server, sessionId, calls } = buildTestServer({});
        const response = await send(
            server,
            sessionId,
            'GET',
            '/api/synthetic/latent-market?kind=equity',
        );
        expect(response.statusCode).toBe(400);
        expect(calls).toHaveLength(0);
    });

    it('asks for the roots when no folder is named', async () => {
        const { server, sessionId, calls } = buildTestServer({
            'synthetic.v1.ops.list_feed_folders': { success: true, message: '', folders: [] },
        });
        const response = await send(server, sessionId, 'GET', '/api/synthetic/feed-folders');
        expect(response.statusCode).toBe(200);
        expect(response.json()).toEqual({ folders: [] });
        expect(calls[0]?.body).toEqual({ parent_id: '' });
    });

    it('refuses a folder request with a parameter it does not know', async () => {
        const { server, sessionId, calls } = buildTestServer({});
        const response = await send(
            server,
            sessionId,
            'GET',
            '/api/synthetic/feed-folders?depth=2',
        );
        expect(response.statusCode).toBe(400);
        expect(calls).toEqual([]);
    });

    it('reads a page of the feeds in a folder, each row saying whether it runs', async () => {
        const feed = {
            id: 'x1',
            kind: 'fx_spot',
            label: 'EUR/USD',
            source_name: 'synthetic.bloomberg.eurusd',
            oresmd_uri: 'oresmd://fx/EUR?type=quote&instrument=fx_spot&quote=rate&ccy=USD',
            folder_id: 'f1',
            enabled: true,
            provider_code: 'bloomberg',
            asset_class_code: 'fx',
            underlying: 'EUR/USD',
            engine: 'geometric',
            ticks_per_hour: 1800,
            auto_start: true,
        };
        const other = { ...feed, id: 'x2', source_name: 'synthetic.bloomberg.gbpusd' };
        const { server, sessionId, calls } = buildTestServer({
            'synthetic.v1.ops.list_folder_feeds': {
                success: true,
                message: '',
                total: 26,
                feeds: [feed, other],
            },
            'synthetic.v1.feed_configs.list': {
                success: true,
                running_feeds: [{ source_name: 'synthetic.bloomberg.eurusd' }],
            },
        });
        const response = await send(
            server,
            sessionId,
            'GET',
            '/api/synthetic/folder-feeds?folder=f1&provider=bloomberg&assetClass=fx&state=started&search=usd&offset=60&limit=30',
        );
        expect(response.statusCode).toBe(200);
        expect(response.json()).toEqual({
            total: 26,
            feeds: [
                { ...feed, running: true },
                { ...other, running: false },
            ],
        });
        expect(calls[0]?.body).toEqual({
            folder_id: 'f1',
            provider_code: 'bloomberg',
            asset_class: 'fx',
            kind: '',
            state: 'started',
            should_run: false,
            search: 'usd',
            offset: 60,
            limit: 30,
        });
    });

    it('asks for the feeds that should run and do not', async () => {
        const { server, sessionId, calls } = buildTestServer({
            'synthetic.v1.ops.list_folder_feeds': {
                success: true,
                message: '',
                total: 0,
                feeds: [],
            },
            'synthetic.v1.feed_configs.list': { success: true, running_feeds: [] },
        });
        const response = await send(
            server,
            sessionId,
            'GET',
            '/api/synthetic/folder-feeds?shouldRun=true',
        );
        expect(response.statusCode).toBe(200);
        expect(calls[0]?.body).toMatchObject({ should_run: true });
    });

    it('asks for the first page of every folder when nothing is named', async () => {
        const { server, sessionId, calls } = buildTestServer({
            'synthetic.v1.ops.list_folder_feeds': {
                success: true,
                message: '',
                total: 0,
                feeds: [],
            },
            'synthetic.v1.feed_configs.list': { success: true, running_feeds: [] },
        });
        const response = await send(server, sessionId, 'GET', '/api/synthetic/folder-feeds');
        expect(response.statusCode).toBe(200);
        expect(calls[0]?.body).toEqual({
            folder_id: '',
            provider_code: '',
            asset_class: '',
            kind: '',
            state: '',
            should_run: false,
            search: '',
            offset: 0,
            limit: 60,
        });
    });

    it('refuses a feed page that asks for too many or for an unknown parameter', async () => {
        const { server, sessionId, calls } = buildTestServer({});
        for (const query of ['limit=500', 'limit=0', 'offset=-1', 'depth=2', 'state=running']) {
            const response = await send(
                server,
                sessionId,
                'GET',
                `/api/synthetic/folder-feeds?${query}`,
            );
            expect(response.statusCode, query).toBe(400);
        }
        expect(calls).toEqual([]);
    });

    it('starts the picked feeds through the service', async () => {
        const { server, sessionId, calls } = buildTestServer({
            'synthetic.v1.ops.start_selected_feeds': {
                success: true,
                message: '2 started, 0 already running, 1 skipped',
                started: 2,
                already_running: 0,
                skipped: 1,
            },
        });
        const response = await send(
            server,
            sessionId,
            'POST',
            '/api/synthetic/feed-selection/start',
            { feedIds: ['a', 'b', 'c'] },
        );
        expect(response.statusCode).toBe(200);
        expect(response.json()).toEqual({
            message: '2 started, 0 already running, 1 skipped',
            started: 2,
            alreadyRunning: 0,
            skipped: 1,
        });
        expect(calls[0]?.body).toEqual({
            folder_id: '',
            provider_code: '',
            asset_class: '',
            kind: '',
            state: '',
            should_run: false,
            search: '',
            feed_ids: ['a', 'b', 'c'],
            excluded_ids: [],
        });
    });

    it('starts the feeds that should run, named by a flag in the body', async () => {
        const { server, sessionId, calls } = buildTestServer({
            'synthetic.v1.ops.start_selected_feeds': { success: true, message: '', started: 18 },
        });
        const response = await send(
            server,
            sessionId,
            'POST',
            '/api/synthetic/feed-selection/start',
            { shouldRun: true },
        );
        expect(response.statusCode).toBe(200);
        expect(calls[0]?.body).toMatchObject({ should_run: true, feed_ids: [] });
    });

    it('stops the feeds a filter matches, less those left out', async () => {
        const { server, sessionId, calls } = buildTestServer({
            'synthetic.v1.ops.stop_selected_feeds': {
                success: true,
                message: '9 stopped',
                stopped: 9,
            },
        });
        const response = await send(
            server,
            sessionId,
            'POST',
            '/api/synthetic/feed-selection/stop',
            { provider: 'bloomberg', state: 'started', excludedIds: ['x'] },
        );
        expect(response.statusCode).toBe(200);
        expect(response.json()).toEqual({ message: '9 stopped', stopped: 9 });
        expect(calls[0]?.body).toEqual({
            folder_id: '',
            provider_code: 'bloomberg',
            asset_class: '',
            kind: '',
            state: 'started',
            should_run: false,
            search: '',
            feed_ids: [],
            excluded_ids: ['x'],
        });
    });

    it('refuses a selection with a state it does not know or too many ids', async () => {
        const { server, sessionId, calls } = buildTestServer({});
        for (const body of [
            { state: 'running' },
            { feedIds: Array.from({ length: 2001 }, (_, i) => `id${i}`) },
            { unknown: true },
        ]) {
            const response = await send(
                server,
                sessionId,
                'POST',
                '/api/synthetic/feed-selection/start',
                body,
            );
            expect(response.statusCode).toBe(400);
        }
        expect(calls).toEqual([]);
    });

    it('reads an FX mixture as the simple view through the synthetic service', async () => {
        const { server, sessionId, calls } = buildTestServer({
            'synthetic.v1.ops.convert_fx_simple': {
                success: true,
                message: '',
                has_simple_form: true,
                trend_pct_per_hour: 0.05,
                volatility_pct_per_hour: 0.1,
                jump_share_pct: 10,
                half_life_minutes: 0,
            },
        });
        const body = {
            process_type: 'geometric',
            to_simple: true,
            initial_price: 1.1,
            ticks_per_hour: 3600,
            gmm_means: [0],
            gmm_stdevs: [0.001],
            gmm_weights: [1],
        };
        const response = await send(
            server,
            sessionId,
            'POST',
            '/api/synthetic/convert/fx-simple',
            body,
        );
        expect(response.statusCode).toBe(200);
        expect(response.json()).toMatchObject({
            has_simple_form: true,
            volatility_pct_per_hour: 0.1,
            jump_share_pct: 10,
        });
        expect(calls[0]?.body).toMatchObject(body);
    });

    it('refuses an FX simple conversion for an engine it does not know', async () => {
        const { server, sessionId, calls } = buildTestServer({});
        const response = await send(server, sessionId, 'POST', '/api/synthetic/convert/fx-simple', {
            process_type: 'jump',
            to_simple: true,
            initial_price: 1,
            ticks_per_hour: 60,
        });
        expect(response.statusCode).toBe(400);
        expect(calls).toEqual([]);
    });

    it('converts IR parameters to the simple view through the synthetic service', async () => {
        const { server, sessionId, calls } = buildTestServer({
            'synthetic.v1.ops.convert_ir_parameters': {
                success: true,
                message: '',
                has_simple_form: true,
                parameter_names: ['start_rate', 'half_life_years'],
                parameter_values: [0.03, 1.4],
            },
        });
        const response = await send(server, sessionId, 'POST', '/api/synthetic/convert/ir', {
            process_type: 'VASICEK',
            to_simple: true,
            values: { kappa: 0.5, theta: 0.03 },
        });
        expect(response.statusCode).toBe(200);
        expect(response.json()).toEqual({
            has_simple_form: true,
            message: '',
            caution: '',
            values: { start_rate: 0.03, half_life_years: 1.4 },
        });
        expect(calls[0]?.body).toEqual({
            process_type: 'VASICEK',
            to_simple: true,
            parameter_names: ['kappa', 'theta'],
            parameter_values: [0.5, 0.03],
        });
    });

    it('answers 400 with the server words when an IR conversion is refused', async () => {
        const { server, sessionId } = buildTestServer({
            'synthetic.v1.ops.convert_ir_parameters': {
                success: false,
                message: 'The half-life must be longer than zero.',
            },
        });
        const response = await send(server, sessionId, 'POST', '/api/synthetic/convert/ir', {
            process_type: 'VASICEK',
            to_simple: false,
            values: { half_life_years: 0 },
        });
        expect(response.statusCode).toBe(400);
        expect(response.json()).toMatchObject({
            message: 'The half-life must be longer than zero.',
        });
    });

    it('answers 400 with the server words when a preview is refused', async () => {
        const { server, sessionId } = buildTestServer({
            'synthetic.v1.ops.simulate_ir_curve_paths': {
                success: false,
                message: 'Unknown process type: black_karasinski.',
            },
        });
        const response = await send(server, sessionId, 'POST', '/api/synthetic/simulate/ir', {
            process_type: 'black_karasinski',
            parameters: [],
            num_ticks: 10,
            num_paths: 1,
            seed: 1,
        });
        expect(response.statusCode).toBe(400);
        expect(response.json().message).toBe('Unknown process type: black_karasinski.');
    });

    it('previews the curve shape at each ladder row', async () => {
        const { server, sessionId } = buildTestServer({
            'synthetic.v1.ops.preview_ir_curve_shape': {
                success: true,
                message: '',
                points: [
                    { sequence_index: 0, start_tenor_code: '0D', end_tenor_code: '1Y', rate: 0.03 },
                ],
            },
        });
        const response = await send(server, sessionId, 'POST', '/api/synthetic/preview/ir-shape', {
            process_type: 'vasicek',
            parameters: [{ parameter_name: 'kappa', parameter_value: 0.1 }],
            fixed_leg_payment_frequency_code: 'Annual',
            entries: [
                {
                    sequence_index: 0,
                    start_tenor_code: '0D',
                    end_tenor_code: '1Y',
                    instrument_code: 'OIS',
                },
            ],
        });
        expect(response.json().points[0].rate).toBe(0.03);
    });

    it('serves the history of a synthetic row from the synthetic service', async () => {
        const { server, sessionId, calls } = buildTestServer({
            'synthetic.v1.history.get': { success: true, versions: [] },
        });
        const response = await send(
            server,
            sessionId,
            'GET',
            `/api/history?entityType=ores.synthetic.gmm_component&entityId=${ID}`,
        );
        expect(response.statusCode).toBe(200);
        expect(calls[0]?.subject).toBe('synthetic.v1.history.get');
    });
});
