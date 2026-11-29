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
import { Link } from 'react-router';
import { useQuery } from '@tanstack/react-query';
import type {
    ReportBookReadinessView,
    ReportHealthWord,
    ReportUnvaluedTradeView,
} from '@ores/wire-protocol/browser';
import { api } from '../api/client.js';
import { useTranslation } from '../i18n/Provider.js';
import { ReadFailure } from '../operations/GridJobs.js';
import { tradePath } from '../shell/paths.js';
import { Notice, Tag } from '../ui/Primitives.js';

/** The key a run's readiness is cached under, shared by every screen that reads it. */
export const runReadinessKey = (runId: string) => ['reporting-run-readiness', runId] as const;

const FIELD = 'reporting.run.readiness';

/** A run's per-book readiness as the server states it. */
export function useRunReadiness(runId: string) {
    return useQuery({
        queryKey: runReadinessKey(runId),
        queryFn: () => api.reportRunReadiness(runId),
        meta: { quiet: true },
    });
}

/**
 * What one run left out, book by book.
 *
 * The three counts are the run's own rows copied, so this screen draws them and
 * never derives one from another. Every excluded trade is stated: the list is
 * not capped, because a short list of what a run lost understates the loss.
 */
export function RunReadiness({
    runId,
    health,
}: {
    readonly runId: string;
    /** The health word the run page read, which says whether the run finished. */
    readonly health: ReportHealthWord | null;
}): ReactNode {
    const { t } = useTranslation();
    const readiness = useRunReadiness(runId);

    if (readiness.isPending) {
        return <p className="text-sm text-ink-muted">{t('common.loading')}</p>;
    }
    if (readiness.isError) {
        return <ReadFailure error={readiness.error} onRetry={() => void readiness.refetch()} />;
    }
    return (
        <RunReadinessList
            books={readiness.data}
            unfinished={health === 'running' || health === null}
        />
    );
}

/**
 * The books of one run, as the run states them.
 *
 * A run with no book entry is a run whose scope held no trade, which is stated
 * as the run having valued nothing rather than as every book having lost
 * nothing: the two are different answers and only one of them is true.
 */
export function RunReadinessList({
    books,
    unfinished = false,
}: {
    readonly books: readonly ReportBookReadinessView[];
    /** Whether the run has stated nothing because it has not priced, rather than priced nothing. */
    readonly unfinished?: boolean;
}): ReactNode {
    const { t } = useTranslation();
    if (books.length === 0) {
        return <Notice tone="info">{t(unfinished ? `${FIELD}.notYet` : `${FIELD}.none`)}</Notice>;
    }
    return (
        <section className="space-y-4">
            <p className="text-sm text-ink-muted">{t(`${FIELD}.lead`)}</p>
            {books.map((book) => (
                <BookReadiness key={book.book_id} book={book} />
            ))}
        </section>
    );
}

/**
 * A book's own name as the screen draws it.
 *
 * The record keeps the book's id and the name is read beside it, so a book whose
 * name could not be read is named by the first of its id: a failed decoration
 * shortens a title and never hides a book.
 */
export function bookTitleOf(book: ReportBookReadinessView): string {
    return book.book_name === '' ? book.book_id.slice(0, 8) : book.book_name;
}

/** The addresses that stopped one trade, as one line each. */
function Addresses({ trade }: { readonly trade: ReportUnvaluedTradeView }): ReactNode {
    const { t } = useTranslation();
    return (
        <ul className="mt-1 space-y-0.5">
            {trade.addresses.map((address, index) => (
                <li key={`${address.oresmd_uri}/${index}`} className="text-xs text-ink-muted">
                    <span className="font-mono">{address.oresmd_uri}</span>
                    <span className="text-ink-faint"> — {address.gap_cause}</span>
                </li>
            ))}
            {trade.addresses.length === 0 && (
                <li className="text-xs text-ink-faint">{t(`${FIELD}.noAddress`)}</li>
            )}
        </ul>
    );
}

/** One book of a run: its three counts and the trades the run left out of it. */
function BookReadiness({ book }: { readonly book: ReportBookReadinessView }): ReactNode {
    const { t, plural } = useTranslation();
    const figure = (label: string, value: number): ReactNode => (
        <div>
            <div className="text-xs uppercase tracking-wide text-ink-faint">{label}</div>
            <div className="text-lg tabular-nums">{value}</div>
        </div>
    );
    const clean = book.not_valued === 0;
    return (
        <article className="rounded-md border border-line">
            <header className="flex flex-wrap items-center justify-between gap-3 border-b border-line px-3 py-2">
                <h3 className="text-sm font-medium">{bookTitleOf(book)}</h3>
                <Tag tone={clean ? 'up' : 'warn'}>
                    {clean ? t(`${FIELD}.clean`) : plural(`${FIELD}.leftOut`, book.not_valued)}
                </Tag>
            </header>
            <div className="space-y-3 px-3 py-2">
                <div className="flex flex-wrap gap-6">
                    {figure(t(`${FIELD}.booked`), book.booked)}
                    {figure(t(`${FIELD}.valued`), book.valued)}
                    {figure(t(`${FIELD}.notValued`), book.not_valued)}
                </div>
                {clean ? (
                    <p className="text-sm text-ink-muted">{t(`${FIELD}.nothingLeftOut`)}</p>
                ) : (
                    <div className="space-y-2">
                        <div className="text-xs uppercase tracking-wide text-ink-faint">
                            {t(`${FIELD}.trades`)}
                        </div>
                        <ul className="space-y-2">
                            {book.unvalued.map((trade) => (
                                <li key={trade.trade_id}>
                                    <Link
                                        to={tradePath(trade.trade_id)}
                                        className="font-mono text-sm text-accent hover:text-accent-bright"
                                    >
                                        {trade.trade_id.slice(0, 8)}…
                                    </Link>
                                    <Addresses trade={trade} />
                                </li>
                            ))}
                        </ul>
                        {book.unvalued.length < book.not_valued && (
                            <p className="text-xs text-ink-faint">
                                {t(`${FIELD}.unnamed`, {
                                    stated: book.not_valued,
                                    named: book.unvalued.length,
                                })}
                            </p>
                        )}
                    </div>
                )}
            </div>
        </article>
    );
}
