/* -*- mode: typescript; tab-width: 4; indent-tabs-mode: nil -*-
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
 * FOR A PARTICULAR PURPOSE. See the GNU General Public License for more details.
 *
 * You should have received a copy of the GNU General Public License along with
 * this program; if not, write to the Free Software Foundation, Inc., 51 Franklin
 * Street, Fifth Floor, Boston, MA 02110-1301, USA.
 *
 */

import { useQuery } from '@tanstack/react-query';
import type { ReactNode } from 'react';
import { Link } from 'react-router';
import { api, type ProducedLack } from '../api/client.js';
import { useTranslation } from '../i18n/Provider.js';
import { PATHS } from '../shell/paths.js';
import { Notice, Tag } from '../ui/Primitives.js';

const FIELD = 'marketdata.notSetUp';

/** The part of the Market readiness page that lists the inputs that are not set up. */
export const NOT_SET_UP_ANCHOR = 'not-set-up';

/** The kinds of input a party can lack, in the order a screen lists them. */
export const LACK_KINDS = ['funding_curve', 'fx_spot'] as const;

/**
 * The objects that were never built for the lack of one kind of input. One
 * object of one party counts once, whatever number of inputs it lacks.
 */
export function stoppedBy(lacks: readonly ProducedLack[], kind: string): number {
    const objects = new Set<string>();
    for (const lack of lacks) {
        if (lack.kind !== kind) continue;
        for (const name of lack.objects) objects.add(`${lack.partyId}/${lack.objectKind}/${name}`);
    }
    return objects.size;
}

/**
 * One line for each kind of input the parties lack, with the count of the
 * objects it stops and the way to the list of them. The lines keep the objects
 * that are not set up out of the list of faults.
 */
export function NotSetUpNotices({ lacks }: { readonly lacks: readonly ProducedLack[] }): ReactNode {
    const { t, plural } = useTranslation();
    const kinds = LACK_KINDS.filter((kind) => stoppedBy(lacks, kind) > 0);
    if (kinds.length === 0) return null;
    return (
        <ul className="space-y-2">
            {kinds.map((kind) => (
                <li key={kind}>
                    <Notice tone="warn">
                        <span className="flex flex-wrap items-baseline justify-between gap-3">
                            <span>{plural(`${FIELD}.notice.${kind}`, stoppedBy(lacks, kind))}</span>
                            <Link
                                to={`${PATHS.marketReadiness}#${NOT_SET_UP_ANCHOR}`}
                                className="text-accent hover:text-accent-bright"
                            >
                                {t(`${FIELD}.open`)}
                            </Link>
                        </span>
                    </Notice>
                </li>
            ))}
        </ul>
    );
}

/** The lacks of one kind, by the input and then by the party. */
function linesOf(lacks: readonly ProducedLack[], kind: string): readonly ProducedLack[] {
    return lacks
        .filter((lack) => lack.kind === kind)
        .toSorted((a, b) => a.key.localeCompare(b.key) || a.party.localeCompare(b.party));
}

/**
 * The inputs the parties lack, by what is missing: each line is one input of
 * one party and the objects that were never built for the lack of it.
 */
export function NotSetUpList({ lacks }: { readonly lacks: readonly ProducedLack[] }): ReactNode {
    const { t, plural } = useTranslation();
    if (lacks.length === 0) return <Notice tone="success">{t(`${FIELD}.none`)}</Notice>;
    const parties = new Set(lacks.map((lack) => lack.partyId)).size > 1;
    return (
        <div className="space-y-4">
            {LACK_KINDS.filter((kind) => stoppedBy(lacks, kind) > 0).map((kind) => (
                <div key={kind} className="space-y-2">
                    <div className="flex flex-wrap items-baseline gap-3">
                        <Tag tone="warn">{t(`${FIELD}.kind.${kind}`)}</Tag>
                        <span className="text-xs tabular-nums text-ink-muted">
                            {plural(`${FIELD}.stops`, stoppedBy(lacks, kind))}
                        </span>
                    </div>
                    <ul className="divide-y divide-line rounded-md border border-line">
                        {linesOf(lacks, kind).map((lack) => (
                            <li
                                key={`${lack.partyId}/${lack.objectKind}/${lack.key}`}
                                className="flex flex-wrap items-baseline gap-x-4 gap-y-1 px-3 py-2 text-sm"
                            >
                                <span className="font-mono">{lack.key}</span>
                                {parties && <span className="text-ink-muted">{lack.party}</span>}
                                <span className="text-xs tabular-nums text-ink-muted">
                                    {plural(`${FIELD}.stops`, lack.objects.length)}
                                </span>
                                <span className="text-xs text-ink-muted">
                                    {lack.objects.join(', ')}
                                </span>
                            </li>
                        ))}
                    </ul>
                </div>
            ))}
        </div>
    );
}

/**
 * The section of the Market readiness page that states what the parties are
 * not set up for. It reads the produced objects for their lacks only, so it
 * asks for one object.
 */
export function NotSetUpSection(): ReactNode {
    const { t } = useTranslation();
    const read = useQuery({
        queryKey: ['market-not-set-up'],
        queryFn: () => api.producedObjects({ limit: 1 }),
        meta: { quiet: true },
    });
    return (
        <section id={NOT_SET_UP_ANCHOR} className="space-y-3">
            <h2 className="text-sm font-medium">{t(`${FIELD}.title`)}</h2>
            <p className="text-sm text-ink-muted">{t(`${FIELD}.lead`)}</p>
            {read.isPending ? (
                <p className="text-sm text-ink-muted">{t('common.loading')}</p>
            ) : read.isError ? (
                <Notice tone="warn">{t(`${FIELD}.unread`)}</Notice>
            ) : (
                <NotSetUpList lacks={read.data.lacks} />
            )}
        </section>
    );
}
