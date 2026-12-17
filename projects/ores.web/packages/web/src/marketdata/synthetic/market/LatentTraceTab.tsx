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
import { api, type LatentObject, type LatentTrace } from '../../../api/client.js';
import { useTranslation } from '../../../i18n/Provider.js';
import { ReadFailure } from '../../../operations/GridJobs.js';
import { logTime } from '../../../operations/LogsPage.js';
import { Card } from '../../../ui/Card.js';
import { Tag } from '../../../ui/Primitives.js';
import { HEALTH_TONE } from '../../listHealth.js';
import { SmileChart } from '../../SmileChart.js';
import { READ_EVERY_MS, useCodeName } from './LatentHealthView.js';
import { HOUR_MS, failsByPart, failsOfValue, type LatentCheck } from './LatentObjectPage.js';
import { latentCubeOf, latentFormat } from './latentShape.js';
import { wireMillis } from '@ores/wire-protocol/browser';

const FIELD = 'marketdata.health.latent.object';

type LatentPath = LatentTrace['paths'][number];
type LatentTurn = NonNullable<LatentTrace['turn']>;

/** The box a line is drawn in. */
export interface LineFrame {
    readonly x0: number;
    readonly x1: number;
    readonly y0: number;
    readonly y1: number;
}

/**
 * The line of one point over the hour from `start` to `end`, on the point's own
 * scale. A value holds until the next sample, so the line steps, and the last
 * value runs to the end of the hour. A point with no value in the hour has no line.
 */
export function pointLine(
    points: LatentPath['points'],
    start: number,
    end: number,
    frame: LineFrame,
): string {
    const placed = points
        .map((point) => ({ at: wireMillis(point.at), value: point.value }))
        .filter((point) => !Number.isNaN(point.at) && point.at >= start && point.at <= end);
    const [first] = placed;
    if (first === undefined || end <= start) return '';
    const values = placed.map((point) => point.value);
    const low = Math.min(...values);
    const span = Math.max(...values) - low;
    const x = (at: number): number =>
        frame.x0 + ((at - start) / (end - start)) * (frame.x1 - frame.x0);
    const y = (value: number): number =>
        span === 0
            ? (frame.y0 + frame.y1) / 2
            : frame.y1 - ((value - low) / span) * (frame.y1 - frame.y0);
    let line = `M${x(first.at)},${y(first.value)}`;
    for (const point of placed.slice(1)) line += `H${x(point.at)}V${y(point.value)}`;
    return `${line}H${x(end)}`;
}

/** One point of an object at the last good sample and at the first bad one. */
export interface TurnRow {
    readonly label: string;
    readonly good: number | undefined;
    readonly bad: number | undefined;
}

/** The points of a turn in the order the first bad sample states them, then any it lacks. */
export function turnRows(turn: LatentTurn): readonly TurnRow[] {
    const good = new Map(turn.lastGood.map((value) => [value.label, value.value]));
    const bad = new Map(turn.firstBad.map((value) => [value.label, value.value]));
    const labels = [...bad.keys(), ...[...good.keys()].filter((label) => !bad.has(label))];
    return labels.map((label) => ({ label, good: good.get(label), bad: bad.get(label) }));
}

/** The trace of the object: how each point moved over the hour, and how it turned from green. */
export function TraceTab({ object }: { readonly object: LatentObject }): ReactNode {
    const { t } = useTranslation();
    const trace = useQuery({
        queryKey: ['synthetic', 'latent-trace', object.name],
        queryFn: () => api.latentTrace(object.name),
        refetchInterval: READ_EVERY_MS,
        meta: { quiet: true },
    });
    if (trace.error !== null)
        return <ReadFailure error={trace.error} onRetry={() => void trace.refetch()} />;
    if (trace.data === undefined) return null;
    const end = wireMillis(trace.data.asOf);
    const parts = failsByPart(object.checks);
    return (
        <div className="space-y-6">
            <Card title={t(`${FIELD}.movesTitle`)}>
                <p className="text-sm text-ink-muted">{t(`${FIELD}.movesLead`)}</p>
                {trace.data.paths.length === 0 ? (
                    <p className="mt-3 text-sm text-ink-muted">{t(`${FIELD}.noMoves`)}</p>
                ) : (
                    <ul className="mt-3 grid gap-2 sm:grid-cols-3 lg:grid-cols-5">
                        {trace.data.paths.map((path) => (
                            <PointTile
                                key={path.label}
                                path={path}
                                end={end}
                                kind={object.kind}
                                failing={failsOfValue(path.label, parts).length > 0}
                            />
                        ))}
                    </ul>
                )}
            </Card>
            <TurnCard turn={trace.data.turn} kind={object.kind} />
        </div>
    );
}

/** One point: its line over the hour, and the lowest and highest value it took. */
function PointTile({
    path,
    end,
    kind,
    failing,
}: {
    readonly path: LatentPath;
    readonly end: number;
    readonly kind: string;
    readonly failing: boolean;
}): ReactNode {
    const { t } = useTranslation();
    const format = latentFormat(kind);
    const values = path.points.map((point) => point.value);
    const low = format(Math.min(...values));
    const high = format(Math.max(...values));
    const line = pointLine(path.points, end - HOUR_MS, end, { x0: 1, x1: 99, y0: 2, y1: 22 });
    return (
        <li
            className="rounded-md border border-line p-2"
            data-latent-point={path.label}
            {...(failing && { 'data-latent-fails': true })}
        >
            <div className="flex items-baseline justify-between gap-2">
                <span className={`font-mono text-xs ${failing ? 'text-down' : ''}`}>
                    {path.label}
                </span>
                <span className="font-mono text-xs tabular-nums">{format(values.at(-1) ?? 0)}</span>
            </div>
            <svg
                viewBox="0 0 100 24"
                preserveAspectRatio="none"
                role="img"
                aria-label={t(`${FIELD}.moveOf`, { point: path.label, low, high })}
                className={`mt-1 h-6 w-full ${failing ? 'text-down' : 'text-accent'}`}
            >
                <path
                    d={line}
                    fill="none"
                    stroke="currentColor"
                    strokeWidth={1.2}
                    vectorEffect="non-scaling-stroke"
                />
            </svg>
            <p className="text-xs text-ink-faint tabular-nums">
                {low} – {high}
            </p>
        </li>
    );
}

/** The last good sample of the object against the first bad one, and the checks that failed. */
function TurnCard({
    turn,
    kind,
}: {
    readonly turn: LatentTurn | null;
    readonly kind: string;
}): ReactNode {
    const { t } = useTranslation();
    const checkName = useCodeName('check');
    if (turn === null)
        return (
            <Card title={t(`${FIELD}.turnTitle`)}>
                <p className="text-sm text-ink-muted">{t(`${FIELD}.noTurn`)}</p>
            </Card>
        );
    const format = latentFormat(kind);
    const parts = failsByPart(turn.failed);
    const good = latentCubeOf(turn.lastGood, kind);
    const bad = latentCubeOf(turn.firstBad, kind);
    const rows = turnRows(turn);
    return (
        <Card title={t(`${FIELD}.turnTitle`)}>
            <p className="text-sm text-ink-muted" data-latent-turn>
                {t(`${FIELD}.turnAt`, {
                    good: logTime(turn.lastGoodAt) ?? '—',
                    bad: logTime(turn.firstBadAt) ?? '—',
                })}
            </p>
            <ul className="mt-3 space-y-2">
                {turn.failed.map((check: LatentCheck) => (
                    <li key={check.code} className="text-sm" data-latent-failed={check.code}>
                        <Tag tone={HEALTH_TONE[check.grade]}>{checkName(check.code)}</Tag>{' '}
                        {check.reason}
                        {check.where.length > 0 && (
                            <span className="text-ink-muted">
                                {' '}
                                {t(`${FIELD}.where`, { cells: check.where.join(', ') })}
                            </span>
                        )}
                    </li>
                ))}
            </ul>
            {good !== undefined && bad !== undefined && (
                <div className="mt-4 space-y-2">
                    <p className="text-sm text-ink-muted">{t(`${FIELD}.turnLegend`)}</p>
                    <SmileChart
                        sets={[{ cube: good }, { cube: bad, dashed: true }]}
                        label={t(`${FIELD}.turnPlot`)}
                        format={format}
                    />
                </div>
            )}
            <table className="mt-4 w-full text-sm" aria-label={t(`${FIELD}.turnTitle`)}>
                <thead>
                    <tr className="text-left text-xs text-ink-faint">
                        <th className="py-1 pr-4 font-normal">{t(`${FIELD}.col.point`)}</th>
                        <th className="py-1 pr-4 font-normal">{t(`${FIELD}.col.lastGood`)}</th>
                        <th className="py-1 pr-4 font-normal">{t(`${FIELD}.col.firstBad`)}</th>
                        <th className="py-1 font-normal">{t(`${FIELD}.col.change`)}</th>
                    </tr>
                </thead>
                <tbody>
                    {rows.map((row) => {
                        const failing = failsOfValue(row.label, parts).length > 0;
                        return (
                            <tr
                                key={row.label}
                                className="border-t border-line-subtle"
                                {...(failing && { 'data-latent-fails': true })}
                            >
                                <td
                                    className={`py-1 pr-4 font-mono text-xs ${failing ? 'text-down' : ''}`}
                                >
                                    {row.label}
                                </td>
                                <td className="py-1 pr-4 font-mono tabular-nums">
                                    {row.good === undefined ? '—' : format(row.good)}
                                </td>
                                <td className="py-1 pr-4 font-mono tabular-nums">
                                    {row.bad === undefined ? '—' : format(row.bad)}
                                </td>
                                <td className="py-1 font-mono tabular-nums">
                                    {row.good === undefined || row.bad === undefined
                                        ? '—'
                                        : (row.bad - row.good).toPrecision(3)}
                                </td>
                            </tr>
                        );
                    })}
                </tbody>
            </table>
        </Card>
    );
}
