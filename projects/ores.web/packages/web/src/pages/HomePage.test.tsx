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

import { describe, expect, it } from 'vitest';
import { QueryClient, QueryClientProvider } from '@tanstack/react-query';
import { renderToStaticMarkup } from 'react-dom/server';
import { MemoryRouter } from 'react-router';
import type {
    Account,
    BusView,
    LoginInfo,
    DeploymentOverview,
    GridView,
    ServiceRosterRow,
    SessionMode,
    StoreBound,
    TenantSummary,
} from '@ores/wire-protocol/browser';
import { TranslationProvider } from '../i18n/Provider.js';
import { enFlat } from '../i18n/locales/en.js';
import {
    DEFAULT_HEALTH_RANGE,
    SERVICES_QUERY_KEY,
    logCountKey,
} from '../operations/InstallationHealth.js';
import { BUS_QUERY_KEY } from '../operations/BusPage.js';
import { GRID_QUERY_KEY } from '../operations/GridPage.js';
import { HOUSEKEEPING_STORES_QUERY_KEY } from '../operations/HousekeepingPage.js';
import type { CapacitySample } from '@ores/wire-protocol/browser';
import { AUDIT_ACCOUNTS_QUERY_KEY, AUDIT_SESSIONS_QUERY_KEY } from './AuditPage.js';
import { HomePage } from './HomePage.js';

/**
 * Home, per mode.
 *
 * The answers are seeded into the query cache rather than stubbed, because
 * what is checked is the screen: the state it states in words, the actions it
 * offers, and that no mode names how the screens were designed.
 */

function tenant(code: string, name: string, status: string): TenantSummary {
    return {
        id: `${code}-0000-4000-8000-000000000000`,
        code,
        name,
        type: 'production',
        description: '',
        hostname: `${code}.example`,
        status,
        registrationDefault: false,
        setup: null,
    };
}

const acme = tenant('acme', 'Acme Corporation', 'active');
const globex = {
    ...tenant('globex', 'Globex Markets', 'bootstrapping'),
    setup: {
        instanceId: 'run-globex',
        status: 'failed',
        stepsDone: 4,
        stepCount: 7,
        error: 'Publishing failed.',
    },
};
const initech = tenant('initech', 'Initech Capital', 'suspended');

const busy: DeploymentOverview = {
    inService: 3,
    onEvaluation: 1,
    settingUp: 1,
    attention: [
        { tenant: globex, reason: 'setup-failed' },
        { tenant: initech, reason: 'suspended' },
    ],
    tenants: [acme, globex],
    totalCount: 9,
    activity: [
        {
            instanceId: 'run-acme',
            tenantName: 'Acme Corporation',
            status: 'completed',
            stepsDone: 7,
            stepCount: 7,
            error: '',
            at: '2026-10-04T09:05:00Z',
        },
    ],
    activityUnavailable: false,
};

const quiet: DeploymentOverview = {
    ...busy,
    attention: [],
    activity: [],
    activityUnavailable: true,
};

/** The signed-in person's own account, as the wiring reads it. */
const signedInAccount: Account = {
    version: 1,
    id: '11111111-1111-4111-8111-111111111111',
    tenantId: '22222222-2222-4222-8222-222222222222',
    username: 'marco',
    fullName: 'Marco Craveiro',
    email: 'marco@example.com',
    accountType: 'user',
    jobTitle: 'Head of Desk',
    reportsToAccountId: null,
    defaultPartyId: null,
    imageId: null,
    modifiedBy: 'marco',
    changeReasonCode: 'common.non_material_update',
    changeCommentary: '',
    performedBy: 'marco',
    recordedAt: '2026-10-05T09:30:00Z',
};

function home(
    mode: SessionMode,
    overview?: DeploymentOverview,
    self?: Account | null,
    seed?: (client: QueryClient) => void,
    path = '/',
): string {
    const client = new QueryClient();
    if (overview !== undefined) {
        client.setQueryData(['overview'], overview);
        client.setQueryData(['tenant-types'], []);
        client.setQueryData(['tenant-statuses'], []);
    }
    seed?.(client);
    return renderToStaticMarkup(
        <QueryClientProvider client={client}>
            <TranslationProvider>
                <MemoryRouter initialEntries={[path]}>
                    <HomePage
                        username="marco"
                        email="marco@example.com"
                        tenantName="Acme Corporation"
                        partyName="Acme London"
                        mode={mode}
                        {...(self !== undefined && { self })}
                    />
                </MemoryRouter>
            </TranslationProvider>
        </QueryClientProvider>,
    );
}

describe('every home', () => {
    it('never names a journey', () => {
        for (const html of [
            home('system-administration', busy),
            home('tenant-administration'),
            home('application'),
        ]) {
            expect(html.toLowerCase()).not.toContain('journey');
        }
    });
});

/** One store the installation keeps, as the bounds view states it. */
function storeBound(overrides: Partial<StoreBound> = {}): StoreBound {
    return {
        code: 'marketdata.ticks',
        display_name: 'Market data ticks',
        description: 'Every tick the feeds served.',
        owner_component: 'marketdata',
        target_kind: 'chunked_table',
        target: 'public.ores_marketdata_ticks_tbl',
        time_column: 'recorded_at',
        measure_kind: 'relation_rows',
        bound_kind: 'policy',
        bound: {
            action: 'drop_chunks',
            retention_days: 90,
            cadence_hours: 24,
            policy_code: 'ticks_90d',
            policy_enabled: true,
            policy_version: 1,
            policy_description: 'A tick is read for a quarter',
            mechanism: 'sweep',
            bounded_now: true,
        },
        last_run: {
            outcome: 'applied',
            ran_at: '2026-10-10T03:00:00.000000Z',
            removed: 3,
            detail: '',
        },
        size: {
            size_bytes: 17874944,
            measure_count: 28799,
            sampled_at: '2026-10-10T03:15:00.000000Z',
        },
        ...overrides,
    };
}

/** A store nothing bounds: the housekeeping panel's one piece of bad news. */
const unboundedStore = storeBound({
    code: 'refdata.calendar_dates',
    display_name: 'Calendar dates',
    bound_kind: 'none',
    bound: {
        action: null,
        retention_days: null,
        cadence_hours: 24,
        policy_code: null,
        policy_enabled: false,
        policy_version: 0,
        policy_description: null,
        mechanism: 'none',
        bounded_now: false,
    },
    last_run: { outcome: null, ran_at: null, removed: 0, detail: null },
    size: {
        size_bytes: 293601280,
        measure_count: 486540,
        sampled_at: '2026-10-10T03:15:00.000000Z',
    },
});

/** A dashboard on which every panel is fine: the quiet overview and every other read healthy. */
function seedHealthy(client: QueryClient): void {
    client.setQueryData(SERVICES_QUERY_KEY, [
        serviceRow('ores.iam.service', 'running'),
        serviceRow('ores.refdata.service', 'running'),
    ]);
    client.setQueryData(logCountKey('error', DEFAULT_HEALTH_RANGE), 0);
    client.setQueryData(logCountKey('warn', DEFAULT_HEALTH_RANGE), 0);
    client.setQueryData(GRID_QUERY_KEY, gridView({ total_hosts: 5, online_hosts: 5 }));
    client.setQueryData([BUS_QUERY_KEY, '15m'], busView({ slow_consumers: 0 }));
    client.setQueryData(HOUSEKEEPING_STORES_QUERY_KEY, {
        read_at: '2026-10-10T12:00:00Z',
        rows: [storeBound()],
    });
    client.setQueryData(['operations', 'housekeeping', 'capacity', '24h'], capacityView());
}

/** The installation's own series: a gigabyte a day gone, with room to spare. */
function capacityView(): {
    samples: readonly CapacitySample[];
    from_at: string;
    to_at: string;
} {
    const GiB = 1024 * 1024 * 1024;
    return {
        samples: [
            {
                sampled_at: '2026-10-10T10:00:00.000000Z',
                database_name: 'ores_dev_solid_dirac',
                host_name: 'Wiener',
                measured_path: '/',
                database_bytes: 1800 * 1024 * 1024,
                disk_free_bytes: 502 * GiB,
                disk_total_bytes: 906 * GiB,
                note: '',
            },
            {
                sampled_at: '2026-10-10T11:00:00.000000Z',
                database_name: 'ores_dev_solid_dirac',
                host_name: 'Wiener',
                measured_path: '/',
                database_bytes: 1810 * 1024 * 1024,
                disk_free_bytes: 501 * GiB,
                disk_total_bytes: 906 * GiB,
                note: '',
            },
        ],
        from_at: '2026-10-09T12:00:00.000000Z',
        to_at: '2026-10-10T12:00:00.000000Z',
    };
}

function serviceRow(name: string, state: 'running' | 'lost' | 'missing'): ServiceRosterRow {
    return {
        service_name: name,
        display_name: name,
        description: '',
        service_account: null,
        slot: 1,
        state,
        instance_id: state === 'missing' ? null : 'instance',
        host_id: null,
        version: state === 'missing' ? null : '0.0.27',
        sampled_at: null,
        age_seconds: null,
    };
}

function gridView(overrides: Partial<GridView> = {}): GridView {
    return {
        sampled_at: '2026-10-10T12:00:00Z',
        total_hosts: 0,
        online_hosts: 0,
        idle_hosts: 0,
        total_workunits: 0,
        total_batches: 0,
        active_batches: 0,
        outcomes_success: 0,
        outcomes_client_error: 0,
        outcomes_no_reply: 0,
        nodes: [],
        ...overrides,
    };
}

function busView(newest: { readonly slow_consumers: number } | null): BusView {
    return {
        sampled_at: newest === null ? null : '2026-10-10T12:00:00Z',
        samples:
            newest === null
                ? []
                : [
                      {
                          sampled_at: '2026-10-10T12:00:00Z',
                          in_msgs: 1,
                          out_msgs: 1,
                          in_bytes: 1,
                          out_bytes: 1,
                          connections: 24,
                          mem_bytes: 1,
                          slow_consumers: newest.slow_consumers,
                      },
                  ],
        streams: [],
    };
}

const ALL_CLEAR = 'Everything is running';

function occurrences(html: string, text: string): number {
    return html.split(text).length - 1;
}

describe("the system administrator's home", () => {
    it('welcomes the person and no longer says how many tenants there are', () => {
        const html = home('system-administration', quiet, undefined, seedHealthy);

        expect(html).toContain('Welcome, marco');
        expect(html).not.toContain('This deployment runs');
    });

    it('has the tabs Dashboard and Modules, on the Dashboard first', () => {
        const html = home('system-administration', quiet, undefined, seedHealthy);

        const order = ['Dashboard', 'Modules'].map((title) => html.indexOf(`>${title}<`));
        expect(order.every((position) => position > 0)).toBe(true);
        expect([...order].sort((a, b) => a - b)).toEqual(order);
        expect(html).toMatch(/aria-selected="true"[^>]*>Dashboard</);
        expect(html).not.toContain('href="/organisation/people"');
    });

    it('has a Tenants, a Services, a Grid, a Message queue, a Housekeeping and a Capacity panel', () => {
        const html = home('system-administration', quiet, undefined, seedHealthy);

        for (const title of [
            'Tenants',
            'Services',
            'Grid',
            'Message queue',
            'Housekeeping',
            'Capacity',
        ]) {
            expect(html).toContain(`>${title}</h2>`);
        }
    });

    it('says Everything is running where a panel reports health, and once more for the whole installation', () => {
        const html = home('system-administration', quiet, undefined, seedHealthy);

        expect(occurrences(html, ALL_CLEAR)).toBe(5);
        /* Housekeeping's subject is the stores, so its mark names them. */
        expect(html).toContain('Every store is bounded');
    });

    it('spends no line on a panel that is fine: its mark says so, and only the top status says it in words', () => {
        const html = home('system-administration', quiet, undefined, seedHealthy);

        expect(occurrences(html, `>${ALL_CLEAR}<`)).toBe(1);
        expect(occurrences(html, `aria-label="${ALL_CLEAR}"`)).toBe(4);
    });

    it("states the database's size against the space its host has left", () => {
        const html = home('system-administration', quiet, undefined, seedHealthy);

        expect(html).toContain('Database size');
        expect(html).toContain('1.8 GiB');
        expect(html).toContain('Free space');
        expect(html).toContain('501.0 GiB');
        expect(html).toContain('Free space lasts');
        /* A gibibyte an hour is 24 GiB a day, so 501 GiB lasts about three weeks. */
        expect(html).toContain('21 days');
        expect(html).toContain('Wiener');
    });

    it('states the stores nothing bounds, and opens the housekeeping screen', () => {
        const html = home('system-administration', quiet, undefined, (client) => {
            seedHealthy(client);
            client.setQueryData(HOUSEKEEPING_STORES_QUERY_KEY, {
                read_at: '2026-10-10T12:00:00Z',
                rows: [unboundedStore, storeBound()],
            });
        });

        expect(html).toContain('1 store is not bounded');
        expect(html).toContain('href="/operations/housekeeping"');
        for (const label of ['Stores', 'Bounded', 'Unbounded', 'Not measured', 'Held']) {
            expect(html).toContain(label);
        }
        /* The two stores' sizes, added up. */
        expect(html).toContain('297.0 MiB');
    });

    it('counts the areas that need the person in the one status at the top', () => {
        const html = home('system-administration', busy, undefined, (client) => {
            seedHealthy(client);
            client.setQueryData(SERVICES_QUERY_KEY, [
                serviceRow('ores.iam.service', 'running'),
                serviceRow('ores.dq.service', 'lost'),
            ]);
            client.setQueryData(GRID_QUERY_KEY, gridView({ total_hosts: 5, online_hosts: 4 }));
            client.setQueryData([BUS_QUERY_KEY, '15m'], busView({ slow_consumers: 2 }));
        });

        expect(html).toContain('4 areas need attention');
    });

    it('still says what needs the person at the top when a panel has nothing to report', () => {
        const html = home('system-administration', busy, undefined, (client) => {
            seedHealthy(client);
            client.setQueryData(GRID_QUERY_KEY, gridView());
            client.setQueryData([BUS_QUERY_KEY, '15m'], busView(null));
        });

        expect(html).toContain('1 area needs attention');
    });

    it('says everything is running at the top when a panel has nothing to report and none needs the person', () => {
        const html = home('system-administration', quiet, undefined, (client) => {
            seedHealthy(client);
            client.setQueryData(GRID_QUERY_KEY, gridView());
        });

        expect(occurrences(html, `>${ALL_CLEAR}<`)).toBe(1);
    });

    it('says nothing at the top until every panel has read, and the panel that has read says so alone', () => {
        const html = home('system-administration', quiet);

        expect(html).not.toContain('area needs attention');
        expect(html).not.toContain('areas need attention');
        expect(occurrences(html, ALL_CLEAR)).toBe(1);
    });

    it('closes the Services panel with the newest release, and the others with when they were read', () => {
        const html = home('system-administration', quiet, undefined, seedHealthy);

        expect(html).toContain('>v0.0.27<');
        expect(occurrences(html, '>Sampled<')).toBe(4);
        expect(html).toContain('12:00:00 UTC');
    });

    it('says how many need attention, in the same words, in the panel that does', () => {
        const html = home('system-administration', busy, undefined, (client) => {
            seedHealthy(client);
            client.setQueryData(SERVICES_QUERY_KEY, [
                serviceRow('ores.iam.service', 'running'),
                serviceRow('ores.dq.service', 'lost'),
            ]);
            client.setQueryData(GRID_QUERY_KEY, gridView({ total_hosts: 5, online_hosts: 4 }));
            client.setQueryData([BUS_QUERY_KEY, '15m'], busView({ slow_consumers: 2 }));
        });

        expect(html).toContain('2 tenants need attention');
        expect(html).toContain('1 service needs attention');
        expect(html).toContain('1 node needs attention');
        expect(html).toContain('2 slow consumers need attention');
        expect(html).not.toContain(ALL_CLEAR);
    });

    it('does not say Everything is running over data a failed refresh left behind', () => {
        const html = home('system-administration', quiet, undefined, (client) => {
            seedHealthy(client);
            const query = client.getQueryCache().build(client, { queryKey: ['overview'] });
            query.setState({
                ...query.state,
                status: 'error',
                error: new Error('the overview could not be read'),
                fetchStatus: 'idle',
            });
        });

        expect(occurrences(html, ALL_CLEAR)).toBe(3);
        expect(html).toContain('Could not be read');
        expect(html).not.toContain('area needs attention');
    });

    it('says so plainly when a panel has nothing to report yet', () => {
        const html = home('system-administration', quiet, undefined, (client) => {
            client.setQueryData(GRID_QUERY_KEY, gridView());
            client.setQueryData([BUS_QUERY_KEY, '15m'], busView(null));
        });

        expect(html).toContain('No node has reported yet');
        expect(html).toContain('No sample yet');
    });

    it('leads each panel to its screen', () => {
        const html = home('system-administration', quiet, undefined, seedHealthy);

        for (const href of [
            '/tenants',
            '/operations/services',
            '/operations/grid',
            '/operations/bus',
            '/operations/housekeeping',
        ]) {
            expect(html).toContain(`href="${href}"`);
        }
    });

    it('states the services running, the errors and the warnings in the Services panel', () => {
        const html = home('system-administration', quiet, undefined, (client) => {
            seedHealthy(client);
            client.setQueryData(logCountKey('error', DEFAULT_HEALTH_RANGE), 7);
            client.setQueryData(logCountKey('warn', DEFAULT_HEALTH_RANGE), 31);
        });

        expect(html).toMatch(/>2 of 2<\/span><span[^>]*>Services running</);
        expect(html).toMatch(/>7<\/span><span[^>]*>Errors, Last hour</);
        expect(html).toMatch(/>31<\/span><span[^>]*>Warnings, Last hour</);
    });

    it('does not repeat the tenants heading and its sentence above the table', () => {
        const html = home('system-administration', busy, undefined, seedHealthy);

        expect(html).not.toContain('The organisations this deployment serves');
        expect(occurrences(html, '>Tenants</h2>')).toBe(1);
    });

    it('states the counts and leads a failed setup to its run and a suspended tenant to its screen', () => {
        const html = home('system-administration', busy, undefined, seedHealthy);

        expect(html).toContain('>3<');
        expect(html).toContain('In service');
        expect(html).toContain('Setup stopped after 4 of 7 steps.');
        expect(html).toContain('href="/tenants/runs/run-globex"');
        expect(html).toContain('Suspended: nobody in it can sign in.');
        expect(html).toContain('href="/tenants/initech"');
    });

    it('names each setup by its tenant, and says so when the setups cannot be read', () => {
        expect(home('system-administration', busy, undefined, seedHealthy)).toContain(
            'Acme Corporation finished setting up',
        );
        expect(home('system-administration', quiet, undefined, seedHealthy)).toContain(
            'The setup history could not be read.',
        );
    });

    it('lists the first tenants, with a way to all of them', () => {
        const html = home('system-administration', busy, undefined, seedHealthy);

        expect(html).toContain('href="/tenants/acme"');
        expect(html).toContain('Showing 2 of 9 tenants');
        expect(html).toContain('>See all<');
    });

    it('shows the panels before anything has been read, saying they are loading', () => {
        const html = home('system-administration');

        expect(html).toContain('>Message queue</h2>');
        expect(html).toContain(enFlat['common.loading']);
        expect(html).not.toContain(ALL_CLEAR);
    });

    it('offers the same cards as the area pages on the Modules tab, and no tenant creation', () => {
        const html = home(
            'system-administration',
            quiet,
            undefined,
            (client) =>
                client.setQueryData(['my-access'], {
                    roles: [{ permissionCodes: ['installation::deployment:read'] }],
                }),
            '/?tab=modules',
        );

        for (const href of ['/tenants', '/refdata', '/operations', '/security']) {
            expect(html).toContain(`href="${href}"`);
        }
        expect(html).not.toContain('href="/operations/');
        expect(html).not.toContain('System health');
        expect(html).not.toContain('href="/tenants/new"');
        expect(html).not.toContain('Add tenant');
    });

    it('shows words and never a translation key on any tab', () => {
        for (const path of ['/', '/?tab=modules']) {
            const html = home('system-administration', busy, undefined, seedHealthy, path);

            expect(html).not.toMatch(/\b(home|shell|operations)\.[a-zA-Z]+\.?[a-zA-Z]*/);
        }
    });

    it('is not shown to a tenant administrator or a member', () => {
        const label = enFlat['operations.overview.running'] ?? '';

        expect(label).not.toBe('');
        expect(home('tenant-administration')).not.toContain(label);
        expect(home('application')).not.toContain(label);
    });
});

describe('the greeting', () => {
    it("shows the name the signed-in person's own account holds", () => {
        expect(home('system-administration', busy, signedInAccount)).toContain(
            'Welcome, Marco Craveiro',
        );
    });

    it('falls back to the username when the account holds no name', () => {
        expect(home('application', undefined, { ...signedInAccount, fullName: '' })).toContain(
            'Welcome, marco',
        );
    });

    it('falls back to the username until the shell has read the account', () => {
        expect(home('system-administration', busy, null)).toContain('Welcome, marco');
    });
});

/** What the tenant dashboard reads, for a tenant with nothing wrong. */
function loginRow(overrides: Partial<LoginInfo> = {}): LoginInfo {
    return {
        tenantId: '22222222-2222-4222-8222-222222222222',
        accountId: '11111111-1111-4111-8111-111111111111',
        lastIp: '',
        lastAttemptIp: '',
        failedLogins: 0,
        locked: false,
        lastLogin: null,
        online: false,
        passwordResetRequired: false,
        ...overrides,
    };
}

function seedTenant(
    options: {
        readonly logins?: readonly LoginInfo[];
        readonly totalLogins?: number;
        readonly waiting?: number;
        readonly mayAnswer?: boolean;
        readonly reports?: Readonly<Record<string, number>>;
    } = {},
): (client: QueryClient) => void {
    return (client) => {
        client.setQueryData(['my-access'], {
            roles: [
                {
                    permissionCodes:
                        options.mayAnswer === false
                            ? [
                                  'iam::accounts:read',
                                  'iam::login_info:read',
                                  'iam::sessions:read',
                                  'refdata::parties:read',
                              ]
                            : ['*'],
                },
            ],
        });
        client.setQueryData([AUDIT_ACCOUNTS_QUERY_KEY], { accounts: [], totalCount: 12 });
        client.setQueryData(['tenant-home-logins'], {
            loginInfo: options.logins ?? [loginRow()],
            totalCount: options.totalLogins ?? (options.logins ?? [loginRow()]).length,
        });
        client.setQueryData([AUDIT_SESSIONS_QUERY_KEY], [{}, {}, {}]);
        client.setQueryData(['tenant-home-requests'], {
            items: [],
            total: options.waiting ?? 0,
            answered: [{}, {}],
        });
        client.setQueryData(['tenant-home-parties'], { parties: [], totalCount: 4 });
        const counts = Object.entries(options.reports ?? { 'completed clean': 1 }).map(
            ([health, count]) => ({ health, count }),
        );
        client.setQueryData(['tenant-home-reports'], {
            counts,
            total: counts.reduce((sum, entry) => sum + entry.count, 0),
        });
    };
}

describe("the tenant administrator's home", () => {
    it('says where they work, with the tabs Dashboard and Modules', () => {
        const html = home('application', undefined, undefined, seedTenant());

        expect(html).toContain('Working for Acme London');
        for (const title of ['Dashboard', 'Modules']) {
            expect(html).toContain(`>${title}<`);
        }
        expect(html).toMatch(/aria-selected="true"[^>]*>Dashboard</);
    });

    it('has a People, a Sign-ins, an Access requests, a Parties and a Reports panel', () => {
        const html = home('application', undefined, undefined, seedTenant());

        for (const title of ['People', 'Sign-ins', 'Access requests', 'Parties', 'Reports']) {
            expect(html).toContain(`>${title}</h2>`);
        }
        expect(html).toContain('href="/requests"');
    });

    it('leaves the Access requests panel out for a person who may not answer them', () => {
        const html = home(
            'tenant-administration',
            undefined,
            undefined,
            seedTenant({ mayAnswer: false }),
        );

        expect(html).not.toContain('>Access requests</h2>');
        expect(html).not.toContain('href="/requests"');
    });

    it('states the figures behind each panel', () => {
        const html = home(
            'tenant-administration',
            undefined,
            undefined,
            seedTenant({ logins: [loginRow({ passwordResetRequired: true })], waiting: 0 }),
        );

        expect(html).toMatch(/>12<\/span><span[^>]*>Accounts</);
        expect(html).toMatch(/>1<\/span><span[^>]*>Password reset due</);
        expect(html).toMatch(/>3<\/span><span[^>]*>Signed in now</);
        expect(html).toMatch(/>4<\/span><span[^>]*>Parties</);
        expect(html).toMatch(/>2<\/span><span[^>]*>Answered</);
    });

    it('marks a count as a lower bound when the records read are not all there are', () => {
        const html = home(
            'application',
            undefined,
            undefined,
            seedTenant({ logins: [loginRow({ locked: true })], totalLogins: 2500 }),
        );

        expect(html).toMatch(/>1\+<\/span><span[^>]*>Locked</);
        expect(html).toMatch(/>0<\/span><span[^>]*>Password reset due</);
    });

    it('says Everything is running once, at the top, when nothing needs the person', () => {
        const html = home('application', undefined, undefined, seedTenant());

        expect(occurrences(html, `>${ALL_CLEAR}<`)).toBe(1);
        expect(occurrences(html, `aria-label="${ALL_CLEAR}"`)).toBe(5);
    });

    it('says in the same words which panel needs the person, and counts them at the top', () => {
        const html = home(
            'tenant-administration',
            undefined,
            undefined,
            seedTenant({
                logins: [
                    loginRow({ locked: true, failedLogins: 5 }),
                    loginRow({ failedLogins: 1 }),
                    loginRow(),
                ],
                waiting: 3,
            }),
        );

        expect(html).toContain('1 locked account needs attention');
        expect(html).toContain('2 accounts with failed sign-ins need attention');
        expect(html).toContain('3 requests need attention');
        expect(html).toContain('3 areas need attention');
        expect(occurrences(html, `>${ALL_CLEAR}<`)).toBe(0);
    });

    it('states how many reports are clean, have errors or failed, and draws their shares', () => {
        const html = home(
            'application',
            undefined,
            undefined,
            seedTenant({
                reports: {
                    'completed clean': 6,
                    'completed with errors': 2,
                    failed: 1,
                    'never run': 3,
                },
            }),
        );

        expect(html).toMatch(/>12<\/span><span[^>]*>Total</);
        expect(html).toMatch(/>6<\/span><span[^>]*>Without errors</);
        expect(html).toMatch(/>2<\/span><span[^>]*>With errors</);
        expect(html).toMatch(/>1<\/span><span[^>]*>Failed</);
        expect(html).toContain('3 reports need attention');
        expect(html).toContain('aria-label="Reports by the health of their latest run"');
        expect(html).toContain('>50%<');
        expect(html).toContain('href="/reporting/reports"');
    });

    it('says there is no report yet, and draws no pie, for a tenant with none', () => {
        const html = home('application', undefined, undefined, seedTenant({ reports: {} }));

        expect(html).toContain('No report yet');
        expect(html).not.toContain('aria-label="Reports by the health of their latest run"');
    });

    it('shows the Reports panel only to a person who may read both the reports and their runs', () => {
        const definitions = 'reporting::report_definitions:read';
        const runs = 'reporting::report_instances:read';
        const shown = (permissionCodes: readonly string[]) =>
            home('application', undefined, undefined, (client) => {
                seedTenant()(client);
                client.setQueryData(['my-access'], { roles: [{ permissionCodes }] });
            }).includes('>Reports</h2>');

        expect(shown([definitions, runs])).toBe(true);
        expect(shown([definitions])).toBe(false);
        expect(shown([runs])).toBe(false);
    });

    it('opens the modules for a link to a tab Home no longer has', () => {
        for (const old of ['active', 'upcoming']) {
            const html = home('application', undefined, undefined, seedTenant(), `/?tab=${old}`);

            expect(html).toMatch(/aria-selected="true"[^>]*>Modules</);
        }
    });

    it('says nothing at the top until the panels have read', () => {
        const html = home('application', undefined, undefined, (client) => {
            client.setQueryData(['my-access'], { roles: [{ permissionCodes: ['*'] }] });
        });

        expect(html).not.toContain('area needs attention');
        expect(html).not.toContain('areas need attention');
        expect(html).not.toContain(ALL_CLEAR);
        expect(html).toContain(enFlat['common.loading']);
    });

    it("offers the tenant's own screens on the Modules tab, and no tenant management", () => {
        const html = home(
            'tenant-administration',
            undefined,
            undefined,
            seedTenant(),
            '/?tab=modules',
        );

        for (const href of [
            '/refdata',
            '/organisation',
            '/requests',
            '/operations',
            '/access',
            '/security',
        ]) {
            expect(html).toContain(`href="${href}"`);
        }
        expect(html).not.toContain('href="/tenants');
    });

    it('opens the market data screen for a person who may read curves', () => {
        const active = home(
            'tenant-administration',
            undefined,
            undefined,
            seedTenant(),
            '/?tab=modules',
        );
        expect(active).toContain('href="/market-data"');
    });

    it('shows words and never a translation key on any tab', () => {
        for (const path of ['/', '/?tab=modules']) {
            const html = home(
                'tenant-administration',
                undefined,
                undefined,
                seedTenant({ waiting: 1 }),
                path,
            );

            expect(html).not.toMatch(/\b(home|shell|operations)\.[a-zA-Z]+\.?[a-zA-Z]*/);
        }
    });
});

describe("the home of the tenant's own modes", () => {
    it('is the same for the declared tenant administration mode, which nothing produces yet', () => {
        const html = home('tenant-administration', undefined, undefined, seedTenant());

        expect(html).toContain('>People</h2>');
        expect(html).toContain('Working for Acme London');
    });
});

/** A member: signed in to a party, holding none of what the dashboard reads. */
function seedMember(client: QueryClient): void {
    client.setQueryData(['my-access'], { roles: [] });
}

describe("a member's home", () => {
    it('lands on the Modules tab, because nothing on the dashboard is theirs to read', () => {
        const html = home('application', undefined, undefined, seedMember);

        expect(html).toContain('Working for Acme London');
        expect(html).not.toContain('>Dashboard<');
        expect(html).toMatch(/aria-selected="true"[^>]*>Modules</);
        expect(html).not.toContain('area needs attention');
        expect(html).not.toContain(ALL_CLEAR);
    });

    it('offers only the screens that are theirs', () => {
        const html = home('application', undefined, undefined, seedMember);

        for (const href of ['/security', '/access', '/refdata', '/requests', '/operations']) {
            expect(html).toContain(`href="${href}"`);
        }
        for (const href of ['/organisation', '/tenants']) {
            expect(html).not.toContain(`href="${href}"`);
        }
        expect(html).not.toContain('href="/tenants');
    });

    it('reads nothing the server would refuse', () => {
        const html = home('application', undefined, undefined, seedMember);

        expect(html).not.toContain('Loading');
    });
});
