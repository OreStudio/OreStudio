/* -*- mode: typescript; tab-width: 4; indent-tabs-mode: nil; c-basic-offset: 4 -*-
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
 * this program; if not, write to the Free Software Foundation, Inc., 51
 * Franklin Street, Fifth Floor, Boston, MA 02110-1301, USA.
 *
 */

import { useQuery } from '@tanstack/react-query';
import { useState, type ReactNode } from 'react';
import {
    api,
    type LatentHistory,
    type LatentHistorySample,
    type LatentObject,
} from '../../../api/client.js';
import { useTranslation } from '../../../i18n/Provider.js';
import { ReadFailure } from '../../../operations/GridJobs.js';
import { logTime } from '../../../operations/LogsPage.js';
import { Card } from '../../../ui/Card.js';
import { Select } from '../../../ui/Primitives.js';
import { SmileChart } from '../../SmileChart.js';
import { latentCubeOf, latentFormat } from './latentShape.js';

/**
 * A latent object before and after a change of its settings.
 *
 * The history keeps one sample of the object a minute, at the minute of its
 * write, so a sample is placed by the instant it was graded from. A comparison
 * draws the last sample graded before the instant chosen, dashed, against the
 * last sample graded before the next change, or the latest one when no change
 * follows. The
 * instants offered are the changes of the feed's settings, the newest first,
 * and the oldest sample kept, so an object whose settings did not change can
 * still be read against where it was.
 */

const FIELD = 'marketdata.health.latent.object.compare';

/** How often the history is read again, in milliseconds: it keeps a sample a minute. */
const READ_HISTORY_EVERY_MS = 60_000;

/** The number of moves the comparison lists, the largest first. */
const MOVES_LISTED = 8;

/** The two samples a comparison draws. */
export interface Comparison {
    readonly before: LatentHistorySample;
    readonly after: LatentHistorySample;
}

/**
 * The instants a comparison can be made at: the changes, the newest first, then
 * the oldest sample. An instant with no sample kept on one side of it, such as
 * the creation of a feed, offers nothing to compare and is left out.
 */
export function compareInstants(history: LatentHistory): readonly string[] {
    const oldest = history.samples[0]?.observedAt;
    const changes = [...history.settingsChanged].reverse();
    const instants =
        oldest === undefined || changes.includes(oldest) ? changes : [...changes, oldest];
    return instants.filter((at) => comparisonAt(history, at) !== undefined);
}

/**
 * The samples a comparison at an instant draws, or nothing when the history
 * holds no sample on one side of it. The oldest sample kept is its own before.
 */
export function comparisonAt(history: LatentHistory, at: string): Comparison | undefined {
    const instant = Date.parse(at);
    const next = history.settingsChanged
        .map((change) => Date.parse(change))
        .filter((change) => change > instant)
        .sort((left, right) => left - right)[0];
    let before: LatentHistorySample | undefined;
    let after: LatentHistorySample | undefined;
    for (const sample of history.samples) {
        const graded = Date.parse(sample.observedAt);
        if (graded <= instant) before = sample;
        if (graded > instant && (next === undefined || graded < next)) after = sample;
    }
    return before === undefined || after === undefined ? undefined : { before, after };
}

/** The values that moved, the largest move first. */
export function largestMoves(
    comparison: Comparison,
    count = MOVES_LISTED,
): readonly { readonly label: string; readonly before: number; readonly after: number }[] {
    const was = new Map(comparison.before.values.map((value) => [value.label, value.value]));
    return comparison.after.values
        .flatMap((value) => {
            const before = was.get(value.label);
            return before === undefined ? [] : [{ label: value.label, before, after: value.value }];
        })
        .sort(
            (left, right) =>
                Math.abs(right.after - right.before) - Math.abs(left.after - left.before),
        )
        .slice(0, count);
}

export function LatentCompare({ object }: { readonly object: LatentObject }): ReactNode {
    const { t } = useTranslation();
    const read = useQuery({
        queryKey: ['latent-history', object.name],
        queryFn: () => api.latentHistory(object.name),
        refetchInterval: READ_HISTORY_EVERY_MS,
        meta: { quiet: true },
    });
    const [asked, setAsked] = useState('');
    if (object.values.length === 0) return null;
    const time = (at: string): string => logTime(at) ?? at;
    const body = ((): ReactNode => {
        if (read.data === undefined) {
            return read.isPending ? (
                <p className="text-sm text-ink-muted">{t('common.loading')}</p>
            ) : (
                <ReadFailure error={read.error} onRetry={() => void read.refetch()} />
            );
        }
        const instants = compareInstants(read.data);
        const at = instants.includes(asked) ? asked : (instants[0] ?? '');
        const comparison = at === '' ? undefined : comparisonAt(read.data, at);
        if (comparison === undefined) {
            return <p className="text-sm text-ink-muted">{t(`${FIELD}.none`)}</p>;
        }
        const format = latentFormat(object.kind);
        const after = latentCubeOf(comparison.after.values, object.kind);
        const before = latentCubeOf(comparison.before.values, object.kind);
        const changes = new Set(read.data.settingsChanged);
        return (
            <div className="space-y-3">
                <label className="flex items-center gap-2 text-sm">
                    <span className="text-ink-muted">{t(`${FIELD}.at`)}</span>
                    <Select value={at} onChange={(event) => setAsked(event.target.value)}>
                        {instants.map((instant) => (
                            <option key={instant} value={instant}>
                                {t(changes.has(instant) ? `${FIELD}.change` : `${FIELD}.oldest`, {
                                    time: time(instant),
                                })}
                            </option>
                        ))}
                    </Select>
                </label>
                <p className="text-xs text-ink-faint" data-latent-compare={at}>
                    {t(`${FIELD}.drawn`, {
                        before: time(comparison.before.observedAt),
                        after: time(comparison.after.observedAt),
                    })}
                </p>
                {after !== undefined && before !== undefined ? (
                    <SmileChart
                        sets={[{ cube: after }, { cube: before, dashed: true }]}
                        label={t(`${FIELD}.title`)}
                        format={format}
                    />
                ) : null}
                <table className="w-full text-sm" aria-label={t(`${FIELD}.moves`)}>
                    <thead>
                        <tr className="text-left text-xs text-ink-faint">
                            <th className="py-1 pr-4 font-normal">{t(`${FIELD}.col.point`)}</th>
                            <th className="py-1 pr-4 font-normal">{t(`${FIELD}.col.before`)}</th>
                            <th className="py-1 pr-4 font-normal">{t(`${FIELD}.col.after`)}</th>
                            <th className="py-1 font-normal">{t(`${FIELD}.col.move`)}</th>
                        </tr>
                    </thead>
                    <tbody>
                        {largestMoves(comparison).map((move) => (
                            <tr key={move.label} className="border-t border-line-subtle">
                                <td className="py-1 pr-4 font-mono text-xs">{move.label}</td>
                                <td className="py-1 pr-4 tabular-nums">{format(move.before)}</td>
                                <td className="py-1 pr-4 tabular-nums">{format(move.after)}</td>
                                <td className="py-1 tabular-nums">
                                    {format(move.after - move.before)}
                                </td>
                            </tr>
                        ))}
                    </tbody>
                </table>
            </div>
        );
    })();
    return (
        <Card title={t(`${FIELD}.title`)}>
            <p className="mb-3 text-sm text-ink-muted">{t(`${FIELD}.lead`)}</p>
            {body}
        </Card>
    );
}
