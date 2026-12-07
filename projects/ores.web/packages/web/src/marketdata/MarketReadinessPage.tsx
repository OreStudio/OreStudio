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

import type { ReactNode } from 'react';
import { useQuery } from '@tanstack/react-query';
import { Link, useSearchParams } from 'react-router';
import type {
    MarketReadinessBreakView,
    MarketReadinessTradeView,
    MarketReadinessView,
} from '@ores/wire-protocol/browser';
import { api } from '../api/client.js';
import { useTranslation } from '../i18n/Provider.js';
import { ReadFailure } from '../operations/GridJobs.js';
import { AreaTrail } from '../shell/AreaTrail.js';
import { PATHS, tradePath } from '../shell/paths.js';
import { Notice, PageHeader, Tag } from '../ui/Primitives.js';
import { NotSetUpSection } from './notSetUp.js';

const FIELD = 'marketdata.readiness';

/** The key a party's readiness is cached under, shared by every screen that reads it. */
export const marketReadinessKey = ['market-readiness'] as const;

/** The causes and remedies the server states, so a code a later build adds is still shown. */
const CAUSES = ['no_series', 'no_point', 'stale'];
const REMEDIES = [
    'none',
    'build_curve',
    'subscribe_publisher',
    'fix_reference_data',
    'extend_series',
];

/** A run of the party's market readiness, as the server answered it. */
export function useMarketReadiness() {
    return useQuery({
        queryKey: marketReadinessKey,
        queryFn: () => api.reportMarketReadiness(),
        meta: { quiet: true },
    });
}

/**
 * The word one code of the server's vocabulary is shown as.
 *
 * A code this build does not know is shown as itself: the server may state a
 * cause sooner than a screen can name it, and hiding it would hide the gap.
 */
function wordOf(t: (key: string) => string, group: 'cause' | 'remedy', code: string): string {
    const known = group === 'cause' ? CAUSES : REMEDIES;
    return known.includes(code) ? t(`${FIELD}.${group}.${code}`) : code;
}

/** One figure of the population, as the server counted it. */
function figure(label: string, value: number): ReactNode {
    return (
        <div>
            <div className="text-xs uppercase tracking-wide text-ink-faint">{label}</div>
            <div className="text-lg tabular-nums">{value}</div>
        </div>
    );
}

/**
 * What the market makes of the party's trades, at today's date.
 *
 * The counts, the breaks, the books and the trades are the readiness read's own,
 * so this screen derives no number and joins nothing: it draws what the server
 * decided and copies the counts it was given. A cause, a book or a trade narrows
 * the view, and the query string is the state, so a reader can send the view.
 */
export function MarketReadinessPage(): ReactNode {
    const { t } = useTranslation();
    return (
        <div className="space-y-6">
            <div>
                <AreaTrail area="marketdata" screen={t(`${FIELD}.title`)} />
                <PageHeader
                    title={t(`${FIELD}.title`)}
                    description={t(`${FIELD}.lead`)}
                    actions={
                        <Link
                            to={PATHS.marketHealth}
                            className="text-sm text-accent hover:text-accent-bright"
                        >
                            {t('marketdata.health.title')}
                        </Link>
                    }
                />
            </div>
            <MarketReadinessBody />
            <NotSetUpSection />
        </div>
    );
}

/** The readiness itself, once the server has answered. */
function MarketReadinessBody(): ReactNode {
    const { t } = useTranslation();
    const readiness = useMarketReadiness();

    if (readiness.isPending) {
        return <p className="text-sm text-ink-muted">{t('common.loading')}</p>;
    }
    if (readiness.isError) {
        return <ReadFailure error={readiness.error} onRetry={() => void readiness.refetch()} />;
    }
    return <Readiness view={readiness.data} />;
}

/** The readiness of one party, with the state the address bar carries. */
export function Readiness({ view }: { readonly view: MarketReadinessView }): ReactNode {
    const { t, plural } = useTranslation();
    const [params, setParams] = useSearchParams();
    const cause = params.get('cause') ?? '';
    const book = params.get('book') ?? '';
    const trade = params.get('trade') ?? '';

    const patch = (next: Readonly<Record<string, string>>): void => {
        const merged = new URLSearchParams(params);
        for (const [key, value] of Object.entries(next)) {
            if (value === '') {
                merged.delete(key);
            } else {
                merged.set(key, value);
            }
        }
        setParams(merged, { replace: true });
    };
    const bookName = (id: string): string =>
        view.books.find((one) => one.book_id === id)?.book_name ?? '';
    const named = (id: string): string => {
        const name = bookName(id);
        return name === '' ? id.slice(0, 8) : name;
    };
    const narrowed = [
        cause === '' ? '' : wordOf(t, 'cause', cause),
        book === '' ? '' : named(book),
        trade,
    ]
        .filter((one) => one !== '')
        .join(' · ');
    const leftOut = view.trades.filter(
        (one) =>
            !one.complete &&
            (book === '' || one.book_id === book) &&
            (trade === '' || one.trade_id === trade) &&
            (cause === '' || one.gaps.some((gap) => gap.gap_cause === cause)),
    );

    return (
        <div className="space-y-6">
            <section className="flex flex-wrap gap-8">
                {figure(t(`${FIELD}.booked`), view.booked)}
                {figure(t(`${FIELD}.complete`), view.complete)}
                {figure(t(`${FIELD}.excluded`), view.excluded)}
            </section>
            <section className="space-y-3">
                <h2 className="text-sm font-medium">{t(`${FIELD}.breaksTitle`)}</h2>
                <p className="text-sm text-ink-muted">{t(`${FIELD}.breaksLead`)}</p>
                {view.breaks.length === 0 ? (
                    <Notice tone="success">{t(`${FIELD}.breaksNone`)}</Notice>
                ) : (
                    <ul className="space-y-2">
                        {view.breaks.map((one) => (
                            <li key={`${one.gap_cause}/${one.remedy_code}`}>
                                <Break
                                    one={one}
                                    selected={cause === one.gap_cause}
                                    onSelect={() =>
                                        patch({
                                            cause: cause === one.gap_cause ? '' : one.gap_cause,
                                        })
                                    }
                                />
                            </li>
                        ))}
                    </ul>
                )}
            </section>
            <section className="space-y-2">
                <h2 className="text-sm font-medium">{t(`${FIELD}.booksTitle`)}</h2>
                <ul className="divide-y divide-line rounded-md border border-line">
                    {view.books.map((one) => (
                        <li key={one.book_id}>
                            <button
                                type="button"
                                aria-pressed={book === one.book_id}
                                onClick={() =>
                                    patch({ book: book === one.book_id ? '' : one.book_id })
                                }
                                className={`flex w-full flex-wrap items-center justify-between gap-3 px-3 py-2 text-left hover:bg-surface-raised ${book === one.book_id ? 'bg-surface-raised' : ''}`}
                            >
                                <span className="text-sm">
                                    {one.book_name === '' ? one.book_id.slice(0, 8) : one.book_name}
                                </span>
                                <span className="flex gap-6 text-xs tabular-nums text-ink-muted">
                                    <span>{plural(`${FIELD}.tradeCount`, one.booked)}</span>
                                    <span>{plural(`${FIELD}.leftOutCount`, one.excluded)}</span>
                                </span>
                            </button>
                        </li>
                    ))}
                </ul>
            </section>
            <section className="space-y-3">
                <div className="flex flex-wrap items-baseline justify-between gap-3">
                    <h2 className="text-sm font-medium">{t(`${FIELD}.tradesTitle`)}</h2>
                    {narrowed !== '' && (
                        <span className="flex items-center gap-3 text-xs text-ink-muted">
                            {t(`${FIELD}.narrowed`, { what: narrowed })}
                            <button
                                type="button"
                                onClick={() => setParams(new URLSearchParams(), { replace: true })}
                                className="text-accent hover:text-accent-bright"
                            >
                                {t(`${FIELD}.clear`)}
                            </button>
                        </span>
                    )}
                </div>
                <p className="text-sm text-ink-muted">{t(`${FIELD}.tradesLead`)}</p>
                {leftOut.length === 0 ? (
                    <Notice tone="success">{t(`${FIELD}.tradesNone`)}</Notice>
                ) : (
                    <ul className="space-y-3">
                        {leftOut.map((one) => (
                            <li
                                key={one.trade_id}
                                className="rounded-md border border-line px-3 py-2"
                            >
                                <div className="flex flex-wrap items-baseline gap-3">
                                    <Link
                                        to={tradePath(one.trade_id)}
                                        className="font-mono text-sm text-accent hover:text-accent-bright"
                                    >
                                        {one.trade_id.slice(0, 8)}…
                                    </Link>
                                    <span className="text-xs text-ink-faint">
                                        {named(one.book_id)}
                                    </span>
                                </div>
                                <Gaps one={one} />
                            </li>
                        ))}
                    </ul>
                )}
            </section>
        </div>
    );
}

/** One cause of gap, as the purchase it is: what it costs and what it would buy. */
function Break({
    one,
    selected,
    onSelect,
}: {
    readonly one: MarketReadinessBreakView;
    readonly selected: boolean;
    readonly onSelect: () => void;
}): ReactNode {
    const { t, plural } = useTranslation();
    return (
        <button
            type="button"
            aria-pressed={selected}
            onClick={onSelect}
            className={`w-full space-y-1 rounded-md border px-3 py-2 text-left hover:bg-surface-raised ${selected ? 'border-accent bg-surface-raised' : 'border-line'}`}
        >
            <div className="flex flex-wrap items-baseline gap-2">
                <Tag tone="warn">{wordOf(t, 'cause', one.gap_cause)}</Tag>
                <span className="text-sm">{wordOf(t, 'remedy', one.remedy_code)}</span>
            </div>
            <div className="flex flex-wrap gap-4 text-xs tabular-nums text-ink-muted">
                <span>{plural(`${FIELD}.addressCount`, one.addresses)}</span>
                <span>{plural(`${FIELD}.tradeCount`, one.trades)}</span>
                <span>{plural(`${FIELD}.bookCount`, one.books)}</span>
            </div>
            <div className="text-xs text-ink-muted">
                {one.trades_freed === 0
                    ? t(`${FIELD}.freedNone`)
                    : plural(`${FIELD}.freed`, one.trades_freed)}
            </div>
        </button>
    );
}

/** Every address that stopped one trade, each a link to the page that holds it. */
function Gaps({ one }: { readonly one: MarketReadinessTradeView }): ReactNode {
    const { t } = useTranslation();
    if (one.gaps.length === 0) {
        return <p className="mt-1 text-xs text-ink-faint">{t(`${FIELD}.gapsNone`)}</p>;
    }
    return (
        <ul className="mt-1 space-y-1">
            {one.gaps.map((gap) => (
                <li key={gap.oresmd_uri} className="text-xs text-ink-muted">
                    <Link
                        to={`${PATHS.fixingSeries}?uri=${encodeURIComponent(gap.oresmd_uri)}`}
                        title={t(`${FIELD}.openSeries`)}
                        className="font-mono text-accent hover:text-accent-bright"
                    >
                        {gap.oresmd_uri}
                    </Link>
                    <span className="text-ink-faint">
                        {' — '}
                        {wordOf(t, 'cause', gap.gap_cause)}
                    </span>
                    <span className="text-ink-faint">
                        {' · '}
                        {wordOf(t, 'remedy', gap.remedy_code)}
                    </span>
                </li>
            ))}
        </ul>
    );
}
