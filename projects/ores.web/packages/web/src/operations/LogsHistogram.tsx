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

/**
 * The shape of the telemetry logs over the range.
 *
 * The chart is the History panel's: one bar per bucket, stacked by the level of
 * the entries it holds, with the legend stating what each colour is and how much
 * of the range it accounts for. A bar's height is the entries of its bucket, so
 * a spike is a tall bar; a segment's height is that level's count, so the
 * segment's share of its own bar is the level's percentage of the bucket.
 *
 * Clicking a bar narrows the table to that bucket, and clicking it again clears
 * the window. A bucket with no entry is a real zero and is not clickable: there
 * is nothing there to read.
 *
 * The level words are the store's own, lower case, and are not translated: the
 * table states the same words in its tag, and one vocabulary for one field is
 * worth more than a translated legend beside an untranslated table.
 */

import type { ReactNode } from 'react';
import { fromWireTimestamp, isWireTimestamp, toWireTimestamp } from '@ores/wire-protocol/browser';
import type { LogsHistogramView, WireTimestamp } from '@ores/wire-protocol/browser';
import { useTranslation } from '../i18n/Provider.js';

/** The levels the chart paints, in the order it stacks them from the floor. */
export const HISTOGRAM_LEVELS = ['error', 'warn', 'info', 'debug', 'other'] as const;
export type HistogramLevel = (typeof HISTOGRAM_LEVELS)[number];

/** The colour one level is painted with, matching the table's own tags. */
const LEVEL_CLASS: Readonly<Record<HistogramLevel, string>> = {
    error: 'bg-down',
    warn: 'bg-warn',
    info: 'bg-accent',
    debug: 'bg-ink-faint',
    other: 'bg-line-strong',
};

/** The column one level is counted in, as the read answers it. */
export function columnOf(view: LogsHistogramView, level: HistogramLevel): readonly number[] {
    switch (level) {
        case 'error':
            return view.error_count;
        case 'warn':
            return view.warn_count;
        case 'info':
            return view.info_count;
        case 'debug':
            return view.debug_count;
        case 'other':
            return view.other_count;
    }
}

/** The entries of one bucket, over every level. */
export function bucketTotal(view: LogsHistogramView, index: number): number {
    return HISTOGRAM_LEVELS.reduce((sum, level) => sum + (columnOf(view, level)[index] ?? 0), 0);
}

/** The tallest bucket, which is the top of the chart. */
export function histogramMaximum(view: LogsHistogramView): number {
    let top = 0;
    for (let index = 0; index < view.bucket_count; index += 1) {
        top = Math.max(top, bucketTotal(view, index));
    }
    return top;
}

/** One level's entries over the whole range, and its share of them all. */
export interface LevelTotal {
    readonly level: HistogramLevel;
    readonly count: number;
    readonly share: number;
}

/** The entries of each level over the range, and each one's share of the total. */
export function levelTotals(view: LogsHistogramView): readonly LevelTotal[] {
    const counts = HISTOGRAM_LEVELS.map((level) => ({
        level,
        count: columnOf(view, level).reduce((sum, value) => sum + value, 0),
    }));
    const all = counts.reduce((sum, entry) => sum + entry.count, 0);
    return counts.map((entry) => ({ ...entry, share: all === 0 ? 0 : entry.count / all }));
}

/** The two instants one bucket covers, or nothing when the axis cannot be read. */
export function bucketBounds(
    view: LogsHistogramView,
    index: number,
): { readonly start: Date; readonly end: Date } | null {
    if (!isWireTimestamp(view.start_time)) {
        return null;
    }
    const start = fromWireTimestamp(view.start_time).getTime();
    if (!Number.isFinite(start)) {
        return null;
    }
    const at = new Date(start + index * view.bucket_seconds * 1000);
    return { start: at, end: new Date(at.getTime() + view.bucket_seconds * 1000) };
}

/** The two instants one bucket covers, as the wire states them. */
export function bucketWindow(
    view: LogsHistogramView,
    index: number,
): { readonly start: WireTimestamp; readonly end: WireTimestamp } | null {
    const bounds = bucketBounds(view, index);
    return bounds === null
        ? null
        : { start: toWireTimestamp(bounds.start), end: toWireTimestamp(bounds.end) };
}

/** A UTC instant as a date and a time, as the table states them. */
export function stampOf(instant: Date): string {
    const iso = instant.toISOString();
    return `${iso.slice(0, 10)} ${iso.slice(11, 16)}`;
}

/**
 * The window a bucket covers, in UTC.
 *
 * The date is stated at both ends when they fall on different days, so a
 * window across midnight names each day rather than repeating one of them.
 */
export function clockRange(start: Date, end: Date): string {
    const sameDay = start.toISOString().slice(0, 10) === end.toISOString().slice(0, 10);
    const from = stampOf(start);
    const to = sameDay ? end.toISOString().slice(11, 16) : stampOf(end);
    return `${from}–${to} UTC`;
}

/** A whole percentage, `<1%` where a share rounds to none, and a dash where the total is zero. */
export function percentOf(count: number, total: number): string {
    if (total <= 0) {
        return '—';
    }
    const percent = (count / total) * 100;
    return percent > 0 && percent < 1 ? '<1%' : `${String(Math.round(percent))}%`;
}

/**
 * The bucket a drilled window names, or nothing when the window is the range
 * preset's rather than a bucket of the chart.
 */
export function selectedBucket(
    view: LogsHistogramView,
    drill: { readonly start: WireTimestamp; readonly end: WireTimestamp } | null,
): number | null {
    if (drill === null) {
        return null;
    }
    for (let index = 0; index < view.bucket_count; index += 1) {
        const window = bucketWindow(view, index);
        if (window !== null && window.start === drill.start && window.end === drill.end) {
            return index;
        }
    }
    return null;
}

/** The hover title of one bucket: its window, its entries, and each level's share. */
function bucketTitle(view: LogsHistogramView, index: number, entries: string): string {
    const bounds = bucketBounds(view, index);
    const total = bucketTotal(view, index);
    const heading =
        bounds === null ? String(total) : `${clockRange(bounds.start, bounds.end)} · ${entries}`;
    const lines = HISTOGRAM_LEVELS.map((level) => ({
        level,
        count: columnOf(view, level)[index] ?? 0,
    }))
        .filter((entry) => entry.count > 0)
        .map((entry) => `${entry.level} ${String(entry.count)} (${percentOf(entry.count, total)})`);
    return [heading, ...lines].join('\n');
}

/**
 * The chart. It draws every bucket of the range, so a quiet stretch reads as a
 * run of short bars and a spike reads as the tall one beside it.
 */
export function LogsHistogram({
    view,
    selected,
    onSelect,
}: {
    readonly view: LogsHistogramView;
    readonly selected: number | null;
    readonly onSelect: (index: number | null) => void;
}): ReactNode {
    const { t } = useTranslation();
    const maximum = histogramMaximum(view);
    const levels = levelTotals(view);
    const totals = levels.filter((entry) => entry.count > 0);
    const all = levels.reduce((sum, entry) => sum + entry.count, 0);
    const first = bucketBounds(view, 0);
    const last = bucketBounds(view, Math.max(0, view.bucket_count - 1));

    if (view.bucket_count === 0 || maximum === 0) {
        return (
            <figure className="m-0 grid gap-1.5 rounded-md border border-line-subtle px-3 py-2">
                <p className="py-6 text-center text-sm text-ink-faint">
                    {t('operations.logs.chart.empty')}
                </p>
            </figure>
        );
    }

    return (
        <figure className="m-0 grid gap-2 rounded-md border border-line-subtle px-3 py-3">
            <div
                className="grid h-32 items-end gap-1 border-b border-line"
                style={{
                    gridTemplateColumns: `repeat(${String(view.bucket_count)}, minmax(0, 1fr))`,
                }}
            >
                {Array.from({ length: view.bucket_count }, (_, index) => {
                    const total = bucketTotal(view, index);
                    const isSelected = selected === index;
                    const entries = t('operations.logs.chart.entries', { total });
                    return (
                        <button
                            type="button"
                            key={index}
                            className={`flex h-full w-full min-w-0 cursor-pointer flex-col-reverse border-0 bg-transparent p-0 hover:bg-surface-hover disabled:cursor-default disabled:hover:bg-transparent ${
                                isSelected
                                    ? 'bg-accent/20 outline outline-1 -outline-offset-1 outline-accent/70'
                                    : ''
                            }`}
                            title={bucketTitle(view, index, entries)}
                            aria-label={bucketTitle(view, index, entries)}
                            aria-pressed={isSelected}
                            disabled={total === 0}
                            onClick={() => onSelect(isSelected ? null : index)}
                        >
                            {HISTOGRAM_LEVELS.map((level) => {
                                const count = columnOf(view, level)[index] ?? 0;
                                if (count === 0) {
                                    return null;
                                }
                                return (
                                    <span
                                        key={level}
                                        className={LEVEL_CLASS[level]}
                                        style={{ height: `${(count / maximum) * 100}%` }}
                                    />
                                );
                            })}
                        </button>
                    );
                })}
            </div>
            <div className="flex justify-between text-[0.7rem] text-ink-faint">
                <span>{first === null ? '' : `${stampOf(first.start)} UTC`}</span>
                <span>{last === null ? '' : `${stampOf(last.end)} UTC`}</span>
            </div>
            <figcaption className="flex flex-wrap gap-x-3 gap-y-1 text-[0.75rem] text-ink-muted">
                {totals.map((entry) => (
                    <span key={entry.level} className="inline-flex items-center gap-1.5">
                        <span
                            className={`h-2.5 w-2.5 rounded-sm ${LEVEL_CLASS[entry.level]}`}
                            aria-hidden
                        />
                        {entry.level} {entry.count} ({percentOf(entry.count, all)})
                    </span>
                ))}
            </figcaption>
        </figure>
    );
}
