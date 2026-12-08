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

import { keepPreviousData, useQueries, useQuery } from '@tanstack/react-query';
import { useState, type ReactNode } from 'react';
import { Link, useNavigate, useSearchParams } from 'react-router';
import { api, type FeedFilter, type FolderFeed } from '../../api/client.js';
import { FlagOf } from '../../images/flags.js';
import { useTranslation } from '../../i18n/Provider.js';
import { DEFAULT_PAGE_SIZE, Pager, pageBounds } from '../../ui/Pager.js';
import { Button, Notice, Select, Tag, cx } from '../../ui/Primitives.js';
import { AddFeed, useMayAddFeed } from './AddFeed.js';
import { useSources } from './adapterStatus.js';
import { ProviderNodeControl } from './feedNode.js';
import { ServingTag, useProviderFacts } from './DashboardTab.js';
import { SourceStrip } from './sourceStrip.js';

import { feedPageOf } from './feedTree.js';
import { frequencyOf } from './frequency.js';
import { ProcessTag } from './processSummary.js';
import { providerName, providersOf, useHiddenProviders, type ProviderEntry } from './providers.js';
import { FEEDS_KEY, useSelectionRuns } from './selectionRuns.js';
import { EVERY_MS, useCollections } from './useCollections.js';

/** The asset classes the synthetic feeds are authored in. */
const ASSET_CLASSES = ['fx', 'interest_rates'] as const;

/** The kinds of feed the generator runs, as the feed list names them. */
const KINDS = ['fx_spot', 'ir_curve', 'fx_vol_surface', 'fx_vol_view'] as const;
type FeedKind = (typeof KINDS)[number];

function isKind(value: string): value is FeedKind {
    return (KINDS as readonly string[]).includes(value);
}

function Underlying({ feed }: { readonly feed: FolderFeed }): ReactNode {
    return (
        <span className="inline-flex items-center gap-2">
            <FlagOf
                source={feed.kind === 'ir_curve' ? 'currency' : 'pair'}
                code={feed.underlying}
            />
            <span className="font-mono text-xs">{feed.underlying}</span>
        </span>
    );
}

/**
 * The Provider screen: the feeds of every provider, or of one, gathered under a
 * property of the feed rather than under a folder tree. A provider combo chooses
 * the provider, and an address that names none shows them all. With one
 * provider chosen, a collection filter narrows it to one collection when it
 * holds several, and the header tag is the state of the provider's source. A
 * row's state is that feed's own run, which is a different fact. Start and Stop
 * in the header are the operator test control: they act on every feed of the
 * chosen provider, so they are not drawn for all providers.
 */
export function ProviderTab(): ReactNode {
    const { t } = useTranslation();
    const navigate = useNavigate();
    const [params, setParams] = useSearchParams();
    const { collections, loaded, error } = useCollections();
    const facts = useProviderFacts();
    const hidden = useHiddenProviders();
    const sources = useSources();
    const providers = providersOf(collections, hidden);
    const chosen = params.get('provider') ?? '';
    const entry: ProviderEntry | undefined = providers.find((one) => one.code === chosen);
    const collection = params.get('collection') ?? '';
    const assetClass = params.get('assetClass') ?? '';
    const named = params.get('kind') ?? '';
    const kind = isKind(named) ? named : '';
    const pageSize = Number(params.get('size')) || DEFAULT_PAGE_SIZE;
    const offset = Math.max(0, Number(params.get('offset')) || 0);

    const change = (patch: Readonly<Record<string, string | undefined>>): void =>
        setParams(
            (current) => {
                const next = new URLSearchParams(current);
                for (const [key, value] of Object.entries(patch)) {
                    if (value === undefined || value === '') {
                        next.delete(key);
                    } else {
                        next.set(key, value);
                    }
                }
                return next;
            },
            { replace: true },
        );
    const narrow = (patch: Readonly<Record<string, string | undefined>>): void =>
        change({ ...patch, offset: undefined });

    const scope: FeedFilter = {
        ...(entry === undefined ? {} : { provider: entry.code }),
        ...(collection === '' ? {} : { folder: collection }),
        ...(assetClass === '' ? {} : { assetClass }),
    };
    const filter: FeedFilter = kind === '' ? scope : { ...scope, kind };
    const filterKey = JSON.stringify(filter);

    const page = useQuery({
        queryKey: [...FEEDS_KEY, filterKey, offset, pageSize],
        queryFn: () => api.folderFeeds(filter, { offset, limit: Math.min(pageSize, 200) }),
        placeholderData: keepPreviousData,
        enabled: providers.length > 0,
        refetchInterval: EVERY_MS,
    });
    const feeds = page.data?.feeds ?? [];
    const total = page.data?.total ?? 0;

    // One feed is read for each kind, because the answer states how many the filter matches.
    const counts = useQueries({
        queries: KINDS.map((one) => ({
            queryKey: [...FEEDS_KEY, JSON.stringify({ ...scope, kind: one }), 0, 1],
            queryFn: () => api.folderFeeds({ ...scope, kind: one }, { offset: 0, limit: 1 }),
            enabled: providers.length > 0,
            refetchInterval: EVERY_MS,
        })),
    });

    const runs = useSelectionRuns();
    const mayAdd = useMayAddFeed();
    const [adding, setAdding] = useState(false);
    const source = entry === undefined ? undefined : sources?.get(entry.code);
    const ask = (action: 'start' | 'stop'): void => {
        if (entry !== undefined) {
            runs.ask(action, {
                name: providerName(entry.code, facts),
                selection: { provider: entry.code },
            });
        }
    };
    const { first, last } = pageBounds(offset, feeds.length);

    return (
        <div className="space-y-4">
            {error !== '' && <Notice tone="error">{error}</Notice>}
            {loaded && collections.length === 0 && (
                <Notice tone="info">{t('marketdata.synthetic.dashboard.none')}</Notice>
            )}
            {providers.length > 0 && (
                <>
                    <div className="flex flex-wrap items-center gap-3">
                        <Select
                            aria-label={t('marketdata.synthetic.provider.provider')}
                            value={entry?.code ?? ''}
                            onChange={(event) =>
                                narrow({ provider: event.target.value, collection: undefined })
                            }
                        >
                            <option value="">{t('marketdata.rateLadder.allProviders')}</option>
                            {providers.map((one) => (
                                <option key={one.code} value={one.code}>
                                    {providerName(one.code, facts)}
                                </option>
                            ))}
                        </Select>
                        {entry !== undefined && <ServingTag source={source} />}
                        <span className="text-sm text-ink-muted">
                            {t('marketdata.synthetic.provider.feedsCount', {
                                count: total.toLocaleString(),
                            })}
                        </span>
                        <span className="ml-auto flex items-center gap-2">
                            {/* A provider with no source of its own, such as latent, is held by the
                                vendors' sources: its feeds stop and start as nodes of the graph. */}
                            {entry !== undefined &&
                                sources !== undefined &&
                                source === undefined && (
                                    <ProviderNodeControl
                                        provider={entry.code}
                                        name={providerName(entry.code, facts)}
                                    />
                                )}
                            {runs.mayRun && source !== undefined && (
                                <>
                                    <Button size="sm" onClick={() => ask('start')}>
                                        {t('marketdata.synthetic.runs.start')}
                                    </Button>
                                    <Button size="sm" onClick={() => ask('stop')}>
                                        {t('marketdata.synthetic.runs.stop')}
                                    </Button>
                                </>
                            )}
                            {mayAdd && (
                                <Button variant="primary" onClick={() => setAdding(true)}>
                                    {t('marketdata.synthetic.provider.add')}
                                </Button>
                            )}
                        </span>
                    </div>
                    {entry !== undefined && <SourceStrip provider={entry.code} />}
                    <div className="flex flex-wrap items-center gap-2 text-sm">
                        <span className="text-ink-muted">
                            {t('marketdata.synthetic.provider.assetClass')}
                        </span>
                        <div className="w-48 shrink-0">
                            <Select
                                aria-label={t('marketdata.synthetic.provider.assetClass')}
                                value={assetClass}
                                onChange={(event) => narrow({ assetClass: event.target.value })}
                            >
                                <option value="">
                                    {t('marketdata.synthetic.provider.allAssetClasses')}
                                </option>
                                {ASSET_CLASSES.map((code) => (
                                    <option key={code} value={code}>
                                        {t(`marketdata.synthetic.assetClass.${code}`)}
                                    </option>
                                ))}
                            </Select>
                        </div>
                        <span className="text-ink-muted">
                            {t('marketdata.synthetic.provider.kind')}
                        </span>
                        <div className="w-64 shrink-0">
                            <Select
                                aria-label={t('marketdata.synthetic.provider.kind')}
                                value={kind}
                                onChange={(event) => narrow({ kind: event.target.value })}
                            >
                                <option value="">
                                    {t('marketdata.synthetic.provider.allKinds')}
                                </option>
                                {KINDS.map((one) => (
                                    <option key={one} value={one}>
                                        {t(`marketdata.synthetic.provider.kinds.${one}`)}
                                    </option>
                                ))}
                            </Select>
                        </div>
                        {entry !== undefined && entry.collections.length > 1 && (
                            <>
                                <span className="text-ink-muted">
                                    {t('marketdata.synthetic.provider.collection')}
                                </span>
                                <div className="w-64 shrink-0">
                                    <Select
                                        aria-label={t('marketdata.synthetic.provider.collection')}
                                        value={collection}
                                        onChange={(event) =>
                                            narrow({ collection: event.target.value })
                                        }
                                    >
                                        <option value="">
                                            {t('marketdata.synthetic.provider.allCollections')}
                                        </option>
                                        {entry.collections.map((one) => (
                                            <option key={one.id} value={one.id}>
                                                {one.name}
                                            </option>
                                        ))}
                                    </Select>
                                </div>
                            </>
                        )}
                    </div>
                    <ul
                        aria-label={t('marketdata.synthetic.provider.byKind')}
                        className="flex flex-wrap gap-x-4 gap-y-1 text-sm text-ink-muted"
                    >
                        {KINDS.map((one, index) => (
                            <li key={one}>
                                {t(`marketdata.synthetic.provider.kinds.${one}`)}{' '}
                                <span className="font-medium tabular-nums text-ink">
                                    {counts[index]?.data?.total ?? '–'}
                                </span>
                            </li>
                        ))}
                    </ul>
                    {assetClass !== 'fx' && kind !== 'fx_spot' && kind !== 'ir_curve' && (
                        <p className="text-sm text-ink-muted">
                            {t('marketdata.synthetic.provider.noRatesVolatility')}
                        </p>
                    )}
                    <div className="overflow-x-auto rounded-md border border-line">
                        <table className="w-full text-left text-sm">
                            <thead>
                                <tr className="border-b border-line text-xs text-ink-muted">
                                    {entry === undefined && (
                                        <th className="px-3 py-2 font-medium">
                                            {t('marketdata.synthetic.provider.provider')}
                                        </th>
                                    )}
                                    <th className="px-3 py-2 font-medium">
                                        {t('marketdata.synthetic.provider.columns.underlying')}
                                    </th>
                                    <th className="px-3 py-2 font-medium">
                                        {t('marketdata.synthetic.provider.kind')}
                                    </th>
                                    {(
                                        ['enabled', 'name', 'engine', 'frequency', 'state'] as const
                                    ).map((column) => (
                                        <th key={column} className="px-3 py-2 font-medium">
                                            {t(`marketdata.synthetic.provider.columns.${column}`)}
                                        </th>
                                    ))}
                                </tr>
                            </thead>
                            <tbody>
                                {feeds.map((feed) => {
                                    const every = frequencyOf(feed.ticks_per_hour);
                                    return (
                                        <tr
                                            key={feed.id}
                                            className="cursor-pointer border-b border-line-subtle last:border-b-0 hover:bg-surface-hover"
                                            onClick={() => void navigate(feedPageOf(feed))}
                                        >
                                            {entry === undefined && (
                                                <td className="px-3 py-2">
                                                    {providerName(feed.provider_code, facts)}
                                                </td>
                                            )}
                                            <td className="px-3 py-2">
                                                <Underlying feed={feed} />
                                            </td>
                                            <td className="px-3 py-2">
                                                {isKind(feed.kind)
                                                    ? t(
                                                          `marketdata.synthetic.provider.kinds.${feed.kind}`,
                                                      )
                                                    : feed.kind}
                                            </td>
                                            <td className="px-3 py-2">
                                                <Tag tone={feed.enabled ? 'up' : 'down'}>
                                                    {t(
                                                        feed.enabled
                                                            ? 'marketdata.synthetic.provider.enabled'
                                                            : 'marketdata.synthetic.provider.disabled',
                                                    )}
                                                </Tag>
                                            </td>
                                            <td className="px-3 py-2 font-medium">
                                                <Link
                                                    className="hover:underline"
                                                    to={feedPageOf(feed)}
                                                    onClick={(event) => event.stopPropagation()}
                                                >
                                                    {feed.label}
                                                </Link>
                                            </td>
                                            <td className="px-3 py-2">
                                                <ProcessTag feed={feed} />
                                            </td>
                                            <td className="px-3 py-2 tabular-nums">
                                                {t(
                                                    `marketdata.synthetic.provider.every.${every.unit}`,
                                                    { n: every.n },
                                                )}
                                            </td>
                                            <td className="px-3 py-2">
                                                <Tag tone={feed.running ? 'up' : 'muted'}>
                                                    {t(
                                                        feed.running
                                                            ? 'marketdata.synthetic.state.running'
                                                            : 'marketdata.synthetic.state.stopped',
                                                    )}
                                                </Tag>
                                            </td>
                                        </tr>
                                    );
                                })}
                                {feeds.length === 0 && page.isSuccess && (
                                    <tr>
                                        <td
                                            colSpan={entry === undefined ? 8 : 7}
                                            className="px-3 py-4 text-ink-muted"
                                        >
                                            {t('marketdata.synthetic.provider.none')}
                                        </td>
                                    </tr>
                                )}
                            </tbody>
                        </table>
                    </div>
                    <Pager
                        offset={offset}
                        shown={feeds.length}
                        total={total}
                        pageSize={pageSize}
                        showing={t('marketdata.synthetic.provider.showing', {
                            first: String(first),
                            last: String(last),
                            total: total.toLocaleString(),
                        })}
                        onMove={(next) => change({ offset: next === 0 ? undefined : String(next) })}
                        onPageSize={(size) =>
                            change({
                                size: size === DEFAULT_PAGE_SIZE ? undefined : String(size),
                                offset: undefined,
                            })
                        }
                    />
                </>
            )}
            {adding && <AddFeed collectionId={collection} onClose={() => setAdding(false)} />}
            {runs.dialog}
        </div>
    );
}
