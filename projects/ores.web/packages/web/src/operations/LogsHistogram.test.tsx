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
import type { ReactElement } from 'react';
import { renderToStaticMarkup } from 'react-dom/server';
import type { LogsHistogramView } from '@ores/wire-protocol/browser';
import { TranslationProvider } from '../i18n/Provider.js';
import {
    LogsHistogram,
    bucketBounds,
    bucketTotal,
    bucketWindow,
    histogramMaximum,
    levelTotals,
    percentOf,
    selectedBucket,
} from './LogsHistogram.js';

/**
 * The shape of the range: what a bar's height means, what a segment's share
 * means, and what a click on a bar names.
 *
 * The chart reads the read's own columns, so what is checked is that the
 * numbers become the picture the journey promises: a bar as tall as its bucket,
 * a level's share of the bar, and a bucket's two instants stated in UTC.
 */

const VIEW: LogsHistogramView = {
    read_at: '2026-12-08T09:24:13.000000Z',
    start_time: '2026-12-08T09:00:00.000000Z',
    bucket_seconds: 300,
    bucket_count: 4,
    error_count: [0, 2, 0, 0],
    warn_count: [1, 1, 0, 0],
    info_count: [1, 1, 0, 0],
    debug_count: [0, 0, 0, 0],
    other_count: [0, 0, 0, 0],
};

function render(element: ReactElement): string {
    return renderToStaticMarkup(<TranslationProvider>{element}</TranslationProvider>);
}

describe('the counts a bar is drawn from', () => {
    it('adds every level of a bucket into the bar it draws', () => {
        expect(bucketTotal(VIEW, 0)).toBe(2);
        expect(bucketTotal(VIEW, 1)).toBe(4);
        expect(bucketTotal(VIEW, 2)).toBe(0);
    });

    it('scales the bars to the tallest bucket, so a spike is the tall one', () => {
        expect(histogramMaximum(VIEW)).toBe(4);
        expect(histogramMaximum({ ...VIEW, error_count: [] })).toBe(2);
    });

    it('states each level’s count over the range and its share of them all', () => {
        const totals = levelTotals(VIEW);
        expect(totals.map((entry) => [entry.level, entry.count])).toEqual([
            ['error', 2],
            ['warn', 2],
            ['info', 2],
            ['debug', 0],
            ['other', 0],
        ]);
        expect(totals[0]?.share).toBeCloseTo(1 / 3);
    });
});

describe('a percentage of a bar', () => {
    it('states a whole share, and a dash where there is nothing to share', () => {
        expect(percentOf(2, 4)).toBe('50%');
        expect(percentOf(1, 3)).toBe('33%');
        expect(percentOf(0, 6)).toBe('0%');
        expect(percentOf(0, 0)).toBe('—');
    });

    it('never rounds a real share down to nothing', () => {
        expect(percentOf(1, 1000)).toBe('<1%');
    });
});

describe('the two instants a bar covers', () => {
    it('counts from the start of the axis at the width the read stated', () => {
        expect(bucketBounds(VIEW, 0)?.start.toISOString()).toBe('2026-12-08T09:00:00.000Z');
        expect(bucketBounds(VIEW, 0)?.end.toISOString()).toBe('2026-12-08T09:05:00.000Z');
        expect(bucketBounds(VIEW, 1)?.start.toISOString()).toBe('2026-12-08T09:05:00.000Z');
        expect(bucketBounds(VIEW, 3)?.end.toISOString()).toBe('2026-12-08T09:20:00.000Z');
    });

    it('states them as the wire carries them, so a click names the same bucket', () => {
        expect(bucketWindow(VIEW, 1)).toEqual({
            start: '2026-12-08T09:05:00.000000Z',
            end: '2026-12-08T09:10:00.000000Z',
        });
        expect(selectedBucket(VIEW, bucketWindow(VIEW, 1))).toBe(1);
        expect(selectedBucket(VIEW, null)).toBeNull();
        expect(
            selectedBucket(VIEW, {
                start: '2026-12-08T08:00:00.000000Z',
                end: '2026-12-08T08:05:00.000000Z',
            }),
        ).toBeNull();
    });
});

describe('the chart', () => {
    it('draws a bar per bucket and marks the one a click drilled into', () => {
        const html = render(<LogsHistogram view={VIEW} selected={1} onSelect={() => undefined} />);

        expect(html).toContain('aria-pressed="true"');
        // The drilled bar states its window, its entries and each level's
        // share of the bar.
        expect(html).toContain('2026-12-08 09:05–09:10 UTC · 4 entries');
        expect(html).toContain('error 2 (50%)');
        expect(html).toContain('warn 1 (25%)');
        expect(html).toContain('info 1 (25%)');
    });

    it('leaves an empty bucket unclickable, because there is nothing to read', () => {
        const html = render(
            <LogsHistogram view={VIEW} selected={null} onSelect={() => undefined} />,
        );
        const buttons = html.match(/<button/g) ?? [];

        expect(buttons).toHaveLength(4);
        expect(html.match(/disabled=""/g) ?? []).toHaveLength(2);
    });

    it('states the legend with each level’s count and share of the range', () => {
        const html = render(
            <LogsHistogram view={VIEW} selected={null} onSelect={() => undefined} />,
        );

        expect(html).toContain('error 2 (33%)');
        expect(html).toContain('warn 2 (33%)');
        expect(html).toContain('info 2 (33%)');
        // A level the range does not hold is not in the legend.
        expect(html).not.toContain('debug 0');
    });

    it('states an empty range as a state rather than an empty chart', () => {
        const html = render(
            <LogsHistogram
                view={{ ...VIEW, bucket_count: 0 }}
                selected={null}
                onSelect={() => undefined}
            />,
        );

        expect(html).toContain('No entries in this range.');
        expect(html).not.toContain('<button');
    });
});
