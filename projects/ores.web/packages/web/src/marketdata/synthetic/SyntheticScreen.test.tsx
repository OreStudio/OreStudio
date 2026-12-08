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

import { describe, expect, it, vi } from 'vitest';
import { QueryClient, QueryClientProvider } from '@tanstack/react-query';
import { renderToStaticMarkup } from 'react-dom/server';
import { MemoryRouter, Route, Routes } from 'react-router';
import type { AccountAccess } from '@ores/wire-protocol/browser';
import type {
    AdapterStatus,
    FeedFolder,
    FolderFeed,
    SyntheticResourceView,
} from '../../api/client.js';
import { TranslationProvider } from '../../i18n/Provider.js';
import { ADAPTERS_KEY } from './adapterStatus.js';
import { FEEDS_KEY } from './selectionRuns.js';
import { SyntheticScreen } from './SyntheticScreen.js';
import { FOLDERS_KEY } from './useCollections.js';
import { HELD_KEY } from './useProviderFeeds.js';

vi.mock('../../session/SessionProvider.js', () => ({
    useActingPartyId: () => 'party-1',
    useSessionTenantId: () => 'ffffffff-ffff-ffff-ffff-ffffffffffff',
}));

function access(codes: string[]): AccountAccess {
    return {
        roles: [
            {
                roleId: '33333333-3333-3333-3333-333333333333' as AccountAccess['roles'][number]['roleId'],
                name: 'Quant',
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

function resource(key: string, name: string): SyntheticResourceView {
    return {
        key,
        entityType: `ores.synthetic.${name}`,
        keyField: 'id',
        writable: true,
        readOnlyBecause: null,
        search: true,
        sortable: [],
        readPermission: `synthetic::${name}s:read`,
        writePermission: `synthetic::${name}s:write`,
        deletePermission: `synthetic::${name}s:delete`,
    };
}

const REGISTRY = [
    resource('fx-feeds', 'fx_spot_generation_config'),
    resource('ir-curve-feeds', 'ir_curve_generation_config'),
];

const ROOT: FeedFolder = {
    id: 'r',
    parent_id: '',
    name: 'Synthetic',
    kind: 'root',
    provider_code: '',
    fx_feeds: 26,
    ir_feeds: 4,
    has_children: true,
};

function collection(
    id: string,
    name: string,
    provider: string,
    fx: number,
    ir: number,
): FeedFolder {
    return {
        id,
        parent_id: 'r',
        name,
        kind: 'collection',
        provider_code: provider,
        fx_feeds: fx,
        ir_feeds: ir,
        has_children: true,
    };
}

const BLOOMBERG = collection('b', 'Bloomberg', 'bloomberg', 13, 0);
const ORE = collection('o', '2016 ORE Samples', 'ore', 13, 4);
const BLOOMBERG_EXTRA = collection('b2', 'Bloomberg Extra', 'bloomberg', 0, 0);

/** One adapter of the market data service, as it reports itself. */
function adapter(provider: string, state: string, demanded: number): AdapterStatus {
    return {
        adapter_id: `${provider}-sim`,
        provider_code: provider,
        state,
        last_heartbeat_at: '2026-10-25T15:00:00Z',
        heartbeat_counter: 42,
        served_count: 26,
        unknown_count: 0,
        demanded_count: demanded,
        routes_seen: 3,
        ticks_last_minute: 60,
        last_tick_age_ms: 200,
        accepted: [],
        rejected: [],
    };
}

/** Bloomberg's source serves its feeds, and the ORE source is demanded 17 ids it does not serve. */
const ADAPTERS = [adapter('bloomberg', 'serving', 13), adapter('ore', 'ready', 17)];

const PROVIDERS = [
    {
        version: 1,
        code: 'bloomberg',
        name: 'Bloomberg',
        kind: 'data_vendor',
        description: 'Simulates Bloomberg composite quotes.',
    },
    {
        version: 1,
        code: 'ore',
        name: 'ORE',
        kind: 'reference',
        description: 'Simulates the ORE examples.',
    },
];

/** The feeds each provider holds, counted from the feeds themselves, and the ones that run. */
const HELD = new Map([
    ['bloomberg', { fx: 13, ir: 0, running: 9 }],
    ['ore', { fx: 13, ir: 4, running: 0 }],
]);

function feed(
    id: string,
    kind: 'fx_spot' | 'ir_curve',
    label: string,
    underlying: string,
    patch: Partial<FolderFeed> = {},
): FolderFeed {
    return {
        id,
        kind,
        label,
        source_name: `synthetic.${id}`,
        oresmd_uri: '',
        folder_id: 'b',
        enabled: true,
        provider_code: 'bloomberg',
        asset_class_code: kind === 'fx_spot' ? 'fx' : 'interest_rates',
        underlying,
        engine: kind === 'fx_spot' ? 'geometric' : 'VASICEK',
        ticks_per_hour: kind === 'fx_spot' ? 1800 : 60,
        auto_start: true,
        ...patch,
    };
}

const EURUSD = feed('eurusd', 'fx_spot', 'EUR/USD', 'EUR/USD');
const GBPUSD = feed('gbpusd', 'fx_spot', 'GBP/USD', 'GBP/USD');
const SOFR = feed('usdsofr', 'ir_curve', 'USD SOFR', 'USD', { enabled: false });

/** The words of the page, with the markup taken out, so a figure sits beside its label. */
function textOf(html: string): string {
    return html
        .replace(/<[^>]*>/g, ' ')
        .replace(/\s+/g, ' ')
        .trim();
}

function render(path: string, seed: (client: QueryClient) => void): string {
    const client = new QueryClient({ defaultOptions: { queries: { retry: false } } });
    client.setQueryData(['registry', 'synthetic'], REGISTRY);
    client.setQueryData([...FOLDERS_KEY, 'roots'], [ROOT]);
    client.setQueryData([...FOLDERS_KEY, 'collections', ['r']], [BLOOMBERG, ORE]);
    client.setQueryData(ADAPTERS_KEY, ADAPTERS);
    client.setQueryData([...HELD_KEY, ['bloomberg', 'ore']], HELD);
    client.setQueryData(['records', 'providers'], PROVIDERS);
    seed(client);
    return renderToStaticMarkup(
        <QueryClientProvider client={client}>
            <TranslationProvider>
                <MemoryRouter initialEntries={[path]}>
                    <Routes>
                        <Route path="/market-data/synthetic" element={<SyntheticScreen />} />
                    </Routes>
                </MemoryRouter>
            </TranslationProvider>
        </QueryClientProvider>,
    );
}

describe('the Synthetic dashboard', () => {
    it('names the two tabs and lists each provider with what it simulates', () => {
        const html = render('/market-data/synthetic', (client) => {
            client.setQueryData(['my-access'], access(['synthetic::*']));
        });
        expect(html).toContain('>Dashboard<');
        expect(html).toContain('>Provider<');
        expect(html).toContain('Bloomberg');
        expect(html).toContain('Simulates Bloomberg composite quotes.');
        expect(html).toContain('Simulates the ORE examples.');
        expect(html).toContain('13 FX · 0 IR');
        expect(html).toContain('>Serving<');
        expect(html).not.toContain('(synthetic)');
        expect(html).not.toContain('Generic');
    });

    it('counts the five figures, the feeds running one by one', () => {
        const html = render('/market-data/synthetic', (client) => {
            client.setQueryData(['my-access'], access(['synthetic::*']));
        });
        const text = textOf(html);
        expect(text).toContain('Providers 2');
        expect(text).toContain('Feeds running 9');
        expect(text).toContain('Feeds stopped 21');
        expect(text).toContain('Ids demanded 30');
        expect(text).toContain('Ticks per minute 120');
    });

    it('counts a feed as running while the source of its provider serves nothing', () => {
        const html = render('/market-data/synthetic', (client) => {
            client.setQueryData(['my-access'], access(['synthetic::*']));
            client.setQueryData(ADAPTERS_KEY, [
                adapter('bloomberg', 'serving', 13),
                adapter('ore', 'serving', 0),
            ]);
        });
        const text = textOf(html);
        expect(text).toContain('Feeds running 9');
        expect(text).toContain('Feeds stopped 21');
        expect(html).toContain('>Stopped<');
        expect(html).not.toContain('demanded ids are not being served');
    });

    it('keeps the tiles on the feeds that run while no source serves', () => {
        const html = render('/market-data/synthetic', (client) => {
            client.setQueryData(['my-access'], access(['synthetic::*']));
            client.setQueryData(ADAPTERS_KEY, [
                adapter('bloomberg', 'ready', 13),
                adapter('ore', 'ready', 17),
            ]);
        });
        const text = textOf(html);
        expect(text).toContain('Feeds running 9');
        expect(text).toContain('Feeds stopped 21');
        expect(text).toContain('30 demanded ids are not being served.');
    });

    it('counts no feed as stopped while every feed runs', () => {
        const html = render('/market-data/synthetic', (client) => {
            client.setQueryData(['my-access'], access(['synthetic::*']));
            client.setQueryData(
                [...HELD_KEY, ['bloomberg', 'ore']],
                new Map([
                    ['bloomberg', { fx: 13, ir: 0, running: 13 }],
                    ['ore', { fx: 13, ir: 4, running: 17 }],
                ]),
            );
        });
        const text = textOf(html);
        expect(text).toContain('Feeds running 30');
        expect(text).toContain('Feeds stopped 0');
    });

    it('alerts only for demanded ids that are not being served', () => {
        const html = render('/market-data/synthetic', (client) => {
            client.setQueryData(['my-access'], access(['synthetic::*']));
        });
        expect(html).toContain('17 demanded ids are not being served.');
        expect(html).not.toContain('13 demanded ids are not being served.');
    });

    it('opens the Provider screen on the provider of a row', () => {
        const html = render('/market-data/synthetic', (client) => {
            client.setQueryData(['my-access'], access(['synthetic::*']));
        });
        expect(html).toContain('href="/market-data/synthetic?tab=provider&amp;provider=bloomberg"');
    });

    it('offers no start or stop to a person who may write the feeds but not run them', () => {
        const html = render('/market-data/synthetic', (client) => {
            client.setQueryData(
                ['my-access'],
                access([
                    'synthetic::fx_spot_generation_configs:read',
                    'synthetic::fx_spot_generation_configs:write',
                ]),
            );
        });
        expect(html).toContain('Bloomberg');
        expect(html).not.toContain('>Start feeds<');
        expect(html).not.toContain('>Stop feeds<');
    });

    it('offers start and stop, in their words, to a person who holds the run permission', () => {
        const html = render('/market-data/synthetic', (client) => {
            client.setQueryData(
                ['my-access'],
                access(['synthetic::fx_spot_generation_configs:read', 'synthetic::feeds:run']),
            );
        });
        expect(html).toContain('>Start feeds<');
        expect(html).toContain('>Stop feeds<');
    });
});

describe('the Synthetic Provider screen', () => {
    function seeded(client: QueryClient, codes: string[]): void {
        client.setQueryData(['my-access'], access(codes));
        client.setQueryData([...FEEDS_KEY, '{"provider":"bloomberg"}', 0, 15], {
            total: 3,
            feeds: [{ ...EURUSD, running: true }, { ...GBPUSD, running: false }, SOFR],
        });
    }

    it('lists the feeds of a provider with the columns the prototype signs off', () => {
        const html = render('/market-data/synthetic?tab=provider&provider=bloomberg', (client) =>
            seeded(client, ['synthetic::*']),
        );
        expect(html).toContain('>State<');
        expect(html).toContain('>Enabled<');
        expect(html).toContain('>Name<');
        expect(html).toContain('>Asset class<');
        expect(html).toContain('>Underlying<');
        expect(html).toContain('>Engine<');
        expect(html).toContain('>Frequency<');
        expect(html).toContain('EUR/USD');
        expect(html).toContain('USD SOFR');
        expect(html).toContain('>Geometric<');
        expect(html).toContain('>Vasicek<');
        expect(html).toContain('Every 2 s');
        expect(html).toContain('Every 1 min');
        expect(html).toContain('>Interest rate<');
        expect(html).toContain('>Enabled<');
        expect(html).toContain('>Disabled<');
        expect(html).toContain('href="/market-data/synthetic/fx/eurusd"');
        expect(html).toContain('href="/market-data/synthetic/ir/usdsofr"');
    });

    it('opens on every provider when the address names none, and states the provider of each feed', () => {
        const html = render('/market-data/synthetic?tab=provider', (client) => {
            client.setQueryData(['my-access'], access(['synthetic::*']));
            client.setQueryData([...FEEDS_KEY, '{}', 0, 15], {
                total: 3,
                feeds: [EURUSD, GBPUSD, SOFR],
            });
        });
        expect(html).toMatch(/<option value="" selected="">[^<]+<\/option>/);
        const header = html.slice(html.indexOf('<thead>'), html.indexOf('<tbody>'));
        expect(header.indexOf('Provider')).toBeGreaterThan(-1);
        expect(header.indexOf('Provider')).toBeLessThan(header.indexOf('Underlying'));
        expect(html).toContain('EUR/USD');
        expect(html).toContain('USD SOFR');
        expect(html).not.toContain('>Start feeds<');
    });

    it('states no provider column when one provider is chosen', () => {
        const html = render('/market-data/synthetic?tab=provider&provider=bloomberg', (client) =>
            seeded(client, ['synthetic::*']),
        );
        const header = html.slice(html.indexOf('<thead>'), html.indexOf('<tbody>'));
        expect(header).not.toContain('Provider');
        expect(html).toMatch(/<option value="bloomberg" selected="">/);
    });

    it('states the kind of each feed, and how many feeds each kind holds', () => {
        const html = render('/market-data/synthetic?tab=provider&provider=bloomberg', (client) => {
            seeded(client, ['synthetic::*']);
            client.setQueryData(
                [...FEEDS_KEY, '{"provider":"bloomberg","kind":"fx_vol_view"}', 0, 1],
                { total: 14, feeds: [] },
            );
        });
        const header = html.slice(html.indexOf('<thead>'), html.indexOf('<tbody>'));
        expect(header.indexOf('Underlying')).toBeLessThan(header.indexOf('Kind'));
        const body = html.slice(html.indexOf('<tbody>'));
        expect(body).toContain('>Spot<');
        expect(body).toContain('>Curve<');
        const counts = html.slice(
            html.indexOf('aria-label="Feeds by kind"'),
            html.indexOf('<thead>'),
        );
        expect(counts).toMatch(/Volatility view[^0-9]*14/);
        expect(counts).toContain('Latent volatility surface');
    });

    it('narrows the table to the kind the address names', () => {
        const html = render(
            '/market-data/synthetic?tab=provider&provider=bloomberg&kind=fx_vol_view',
            (client) => {
                client.setQueryData(['my-access'], access(['synthetic::*']));
                client.setQueryData(
                    [...FEEDS_KEY, '{"provider":"bloomberg","kind":"fx_vol_view"}', 0, 15],
                    { total: 1, feeds: [{ ...EURUSD, kind: 'fx_vol_view' }] },
                );
            },
        );
        expect(html).toMatch(/<option value="fx_vol_view" selected="">Volatility view<\/option>/);
        expect(html.slice(html.indexOf('<tbody>'))).toContain('>Volatility view<');
    });

    it('states that no interest rate volatility is simulated, except where only FX shows', () => {
        const all = render('/market-data/synthetic?tab=provider&provider=bloomberg', (client) =>
            seeded(client, ['synthetic::*']),
        );
        expect(all).toContain('No interest rate volatility is simulated.');
        const fx = render(
            '/market-data/synthetic?tab=provider&provider=bloomberg&assetClass=fx',
            (client) => seeded(client, ['synthetic::*']),
        );
        expect(fx).not.toContain('No interest rate volatility is simulated.');
    });

    it('has no oresmd URI column, no search and no folder tree', () => {
        const html = render('/market-data/synthetic?tab=provider&provider=bloomberg', (client) =>
            seeded(client, ['synthetic::*']),
        );
        expect(html).not.toContain('oresmd URI');
        expect(html).not.toContain('Search every provider');
        expect(html).not.toContain('role="tree"');
    });

    it('offers the whole list or one asset class', () => {
        const html = render('/market-data/synthetic?tab=provider&provider=bloomberg', (client) =>
            seeded(client, ['synthetic::*']),
        );
        expect(html).toContain('Asset class');
        expect(html).toContain('All asset classes');
        expect(html).not.toContain('Group by');
    });

    it('lists the underlying first and no asset class separators', () => {
        const html = render('/market-data/synthetic?tab=provider&provider=bloomberg', (client) =>
            seeded(client, ['synthetic::*']),
        );
        const header = html.slice(html.indexOf('<thead>'), html.indexOf('<tbody>'));
        expect(header.indexOf('Underlying')).toBeLessThan(header.indexOf('State'));
        expect(html).not.toContain('FX · 2');
    });

    it('shows the collection filter only for a provider that holds several collections', () => {
        const one = render('/market-data/synthetic?tab=provider&provider=bloomberg', (client) =>
            seeded(client, ['synthetic::*']),
        );
        expect(one).not.toContain('All collections');
        const two = render('/market-data/synthetic?tab=provider&provider=bloomberg', (client) => {
            client.setQueryData(['my-access'], access(['synthetic::*']));
            client.setQueryData(
                [...FOLDERS_KEY, 'collections', ['r']],
                [BLOOMBERG, BLOOMBERG_EXTRA, ORE],
            );
            client.setQueryData([...FEEDS_KEY, '{"provider":"bloomberg"}', 0, 15], {
                total: 3,
                feeds: [EURUSD, GBPUSD, SOFR],
            });
        });
        expect(two).toContain('All collections');
        expect(two).toContain('Bloomberg Extra');
    });

    it('reads each feed as running from its own run, not from its provider source', () => {
        const running = render(
            '/market-data/synthetic?tab=provider&provider=bloomberg',
            (client) => {
                seeded(client, ['synthetic::*']);
                client.setQueryData(ADAPTERS_KEY, [adapter('bloomberg', 'serving', 13)]);
                client.setQueryData([...FEEDS_KEY, '{"provider":"bloomberg"}', 0, 15], {
                    total: 3,
                    feeds: [{ ...EURUSD, running: true }, { ...GBPUSD, running: false }, SOFR],
                });
            },
        );
        expect(running).toContain('>Serving<');
        expect(running).toContain('>Running<');
        expect(running).toContain('>Stopped<');
    });

    it('reads a feed as stopped while the source of its provider serves', () => {
        const html = render('/market-data/synthetic?tab=provider&provider=bloomberg', (client) => {
            seeded(client, ['synthetic::*']);
            client.setQueryData(ADAPTERS_KEY, [adapter('bloomberg', 'serving', 13)]);
            client.setQueryData([...FEEDS_KEY, '{"provider":"bloomberg"}', 0, 15], {
                total: 1,
                feeds: [{ ...EURUSD, running: false }],
            });
        });
        expect(html).toContain('>Serving<');
        expect(html).not.toContain('>Running<');
        expect(html).toContain('>Stopped<');
    });

    it('offers start and stop in the header to a person who holds the run permission', () => {
        const html = render('/market-data/synthetic?tab=provider&provider=bloomberg', (client) =>
            seeded(client, ['synthetic::*']),
        );
        expect(html).toContain('>Start feeds<');
        expect(html).toContain('>Stop feeds<');
    });

    it('shows the provider simulated source above its feeds, with a Stop for an operator', () => {
        const html = render('/market-data/synthetic?tab=provider&provider=bloomberg', (client) => {
            seeded(client, ['synthetic::*']);
            client.setQueryData(
                ['simulated-sources'],
                [
                    {
                        source_name: 'bloomberg-a',
                        provider_code: 'bloomberg',
                        stopped: false,
                        served_feeds: 54,
                        held_surfaces: 14,
                        surfaces_only_held_here: 0,
                    },
                ],
            );
        });
        expect(html).toContain('data-source-strip');
        expect(html).toContain('bloomberg-a');
        expect(html).toContain('>Stop source<');
    });

    it('offers a reader the rows and no start or stop', () => {
        const html = render('/market-data/synthetic?tab=provider&provider=bloomberg', (client) =>
            seeded(client, ['synthetic::fx_spot_generation_configs:read']),
        );
        expect(html).toContain('EUR/USD');
        expect(html).not.toContain('>Start feeds<');
        expect(html).not.toContain('Add feed');
    });

    it('pages with the standard pager', () => {
        const html = render('/market-data/synthetic?tab=provider&provider=bloomberg', (client) =>
            seeded(client, ['synthetic::*']),
        );
        expect(html).toContain('1 to 3 of 3');
        expect(html).toContain('>Previous<');
        expect(html).toContain('>Next<');
    });
});
