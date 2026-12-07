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

import type { ReactNode } from 'react';
import { useQuery } from '@tanstack/react-query';
import { Link, useSearchParams } from 'react-router';
import {
    api,
    type ProducedHealth,
    type ProducedKind,
    type ProducedObject,
    type ProducedObjects,
} from '../api/client.js';
import { useTranslation } from '../i18n/Provider.js';
import type { Translate } from '../inbox/kinds.js';
import type {
    ListColumn,
    ListFilter,
    ListNote,
    ListPage,
    PageRequest,
} from '../refdata/RecordList.js';
import { Tag } from '../ui/Primitives.js';

const FIELD = 'marketdata.health';

/** The filter of a list that holds the health of its lines, and its name in the address. */
export const HEALTH_FILTER = 'health';

/** The most produced objects one read asks for, which is the most the server answers. */
const MOST_OBJECTS = 500;

/** The healths in the order a ring draws them and a line states them. */
export const HEALTHS: readonly ProducedHealth[] = ['green', 'amber', 'red', 'none'];

export const HEALTH_SWATCH: Readonly<Record<ProducedHealth, string>> = {
    green: 'text-up',
    amber: 'text-warn',
    red: 'text-down',
    none: 'text-ink-faint',
};

export const HEALTH_TONE: Readonly<Record<ProducedHealth, 'up' | 'warn' | 'down' | 'muted'>> = {
    green: 'up',
    amber: 'warn',
    red: 'down',
    none: 'muted',
};

export type HealthCounts = Readonly<Record<ProducedHealth, number>>;

/** The counts of the objects one test selects, by health. */
export function healthCountsOf(
    view: ProducedObjects,
    selects: (entry: ProducedObjects['healthCounts'][number]) => boolean,
): HealthCounts {
    const counts = { green: 0, amber: 0, red: 0, none: 0 };
    for (const entry of view.healthCounts) {
        if (selects(entry)) counts[entry.health] += entry.count;
    }
    return counts;
}

/** The health a text names, or none of them. */
export function healthOf(text: string | null | undefined): ProducedHealth | '' {
    return HEALTHS.find((one) => one === text) ?? '';
}

/** A row of a list with the produced object it is, when the read of the objects holds it. */
export type WithHealth<Row> = Row & { readonly produced?: ProducedObject };

/** The filter a list offers: one health, or every one. */
export function healthFilterOf(t: Translate): ListFilter {
    return {
        kind: 'choice',
        id: HEALTH_FILTER,
        label: t(`${FIELD}.col.health`),
        all: t(`${FIELD}.anyHealth`),
        choices: HEALTHS.map((one) => ({ value: one, label: t(`${FIELD}.grade.${one}`) })),
    };
}

/**
 * One page of a list, each row with its health, and the counts of the kind above it.
 *
 * The health filter is the server's: the produced objects of the health are read
 * first, and the list is asked for their sets by id. So the page and its total
 * are of the filtered set, and the screen filters nothing it was given.
 *
 * A person who may read the list and not the produced objects still reads the
 * list: the rows then state no health and the strip is not drawn. With a health
 * stated the failure is the page's, because the filter cannot be applied.
 *
 * One read answers at most 500 objects. When more have the health stated, the
 * list holds the first 500 and a note says so, because the count of the strip
 * is then more than the list can reach.
 */
export async function readWithHealth<Row extends { readonly publish_id: string }>(
    kind: ProducedKind,
    page: PageRequest,
    partyId: string,
    t: Translate,
    read: (publishIds: readonly string[] | undefined) => Promise<ListPage<Row>>,
): Promise<ListPage<WithHealth<Row>>> {
    const health = healthOf(page.filters[HEALTH_FILTER]);
    const scope = partyId === '' ? {} : { partyId };
    const every = await api
        .producedObjects({ kind, ...scope, limit: MOST_OBJECTS })
        .catch((error: unknown) => {
            if (health !== '') throw error;
            return undefined;
        });
    if (every === undefined) return read(undefined);

    const summary = <HealthStrip counts={healthCountsOf(every, () => true)} selected={health} />;
    const known = new Map(every.objects.map((one) => [one.publishId, one]));
    let wanted: readonly string[] | undefined;
    let cut: ListNote | undefined;
    if (health !== '') {
        const selected = await api.producedObjects({ kind, ...scope, health, limit: MOST_OBJECTS });
        for (const one of selected.objects) known.set(one.publishId, one);
        wanted = selected.objects.map((one) => one.publishId);
        if (wanted.length === 0) return { rows: [], total: 0, summary };
        if (selected.total > wanted.length) {
            cut = {
                tone: 'warn',
                text: t(`${FIELD}.cut`, { shown: wanted.length, total: selected.total }),
            };
        }
    }
    const answer = await read(wanted);
    return {
        ...answer,
        rows: answer.rows.map((row) => {
            const produced = known.get(row.publish_id);
            return produced === undefined ? row : { ...row, produced };
        }),
        ...(cut === undefined ? {} : { notes: [...(answer.notes ?? []), cut] }),
        summary,
    };
}

/** The Health column of a list. */
export function healthColumn<Row>(t: Translate): ListColumn<WithHealth<Row>> {
    return {
        id: 'health',
        header: t(`${FIELD}.col.health`),
        cell: (row) => <HealthMark object={row.produced} />,
    };
}

/** The health of one object as a mark, with the word that says the health is another's. */
export function HealthMark({ object }: { readonly object: ProducedObject | undefined }): ReactNode {
    const { t } = useTranslation();
    if (object === undefined) return <span className="text-ink-faint">—</span>;
    return (
        <span className="whitespace-nowrap">
            <Tag tone={HEALTH_TONE[object.health]}>{t(`${FIELD}.grade.${object.health}`)}</Tag>
            {object.health !== object.ownHealth && (
                <span className="ml-2 text-xs text-ink-faint">{t(`${FIELD}.inherited`)}</span>
            )}
        </span>
    );
}

/**
 * The counts of a kind by health, above its list. A count sets the health filter
 * in the address and keeps the other filters; the count of the health shown
 * clears it.
 */
export function HealthStrip({
    counts,
    selected,
}: {
    readonly counts: HealthCounts;
    readonly selected: ProducedHealth | '';
}): ReactNode {
    const { t } = useTranslation();
    const [params] = useSearchParams();
    const to = (health: ProducedHealth): string => {
        const next = new URLSearchParams(params);
        next.delete('from');
        if (health === selected) next.delete(`f.${HEALTH_FILTER}`);
        else next.set(`f.${HEALTH_FILTER}`, health);
        return `?${next.toString()}`;
    };
    return (
        <div className="flex flex-wrap items-center gap-x-4 gap-y-1 text-sm">
            <span className="text-xs uppercase tracking-wide text-ink-faint">
                {t(`${FIELD}.strip`)}
            </span>
            {HEALTHS.filter((one) => counts[one] > 0).map((one) => (
                <Link
                    key={one}
                    to={to(one)}
                    aria-current={one === selected ? 'true' : undefined}
                    className={`tabular-nums hover:underline ${HEALTH_SWATCH[one]} ${one === selected ? 'font-semibold underline' : ''}`}
                >
                    {t(`${FIELD}.count.${one}`, { count: counts[one] })}
                </Link>
            ))}
        </div>
    );
}

/**
 * The health of the one set a screen draws, for a screen that has no list. The
 * set is found by its name and told from the sets of other parties by its id.
 * A set that is no longer in use is no produced object, so it states no health.
 *
 * The screen draws nothing while the read is pending or when it fails: the
 * health is beside the object and is not what the screen is for.
 */
export function NamedObjectHealth({
    kind,
    name,
    publishId,
}: {
    readonly kind: ProducedKind;
    readonly name: string;
    readonly publishId: string;
}): ReactNode {
    const { t } = useTranslation();
    const read = useQuery({
        queryKey: ['produced-objects', 'named', kind, name],
        queryFn: () => api.producedObjects({ kind, search: name, limit: 50 }),
        enabled: name !== '',
        retry: false,
        meta: { quiet: true },
    });
    const found = (read.data?.objects ?? []).filter((one) => one.publishId === publishId);
    if (found.length === 0) return null;
    return (
        <ul className="space-y-1 text-sm">
            {found.map((one) => {
                const sources = [...new Set(one.inherited.map((issue) => issue.source.name))];
                return (
                    <li key={one.publishId} className="flex flex-wrap items-center gap-x-3">
                        <span className="text-xs uppercase tracking-wide text-ink-faint">
                            {t(`${FIELD}.col.health`)}
                        </span>
                        <HealthMark object={one} />
                        {sources.length > 0 && (
                            <span className="text-xs text-ink-muted">
                                {t(`${FIELD}.from`, { sources: sources.join(', ') })}
                            </span>
                        )}
                    </li>
                );
            })}
        </ul>
    );
}
