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
 */

import { QueryClient, QueryClientProvider } from '@tanstack/react-query';
import { renderToStaticMarkup } from 'react-dom/server';
import { describe, expect, it } from 'vitest';
import type { LatentHistory, LatentHistorySample, LatentObject } from '../../../api/client.js';
import { TranslationProvider } from '../../../i18n/Provider.js';
import { LatentCompare, compareInstants, comparisonAt, largestMoves } from './latentCompare.js';

/**
 * A comparison draws the last sample before an instant against the last sample
 * before the next change, so one change is read on its own.
 */

function sample(at: string, atm: number): LatentHistorySample {
    return {
        sampledAt: at,
        observedAt: at,
        health: 'green',
        values: [
            { label: '1M 25P', value: 0.11 },
            { label: '1M ATM', value: atm },
            { label: '3M ATM', value: 0.104 },
        ],
    };
}

const HISTORY: LatentHistory = {
    object: 'synthetic.latent.fx.fx_vol_surface.audusd',
    samples: [
        sample('2026-12-09T10:00:00Z', 0.1),
        sample('2026-12-09T10:01:00Z', 0.1),
        sample('2026-12-09T10:02:00Z', 0.2),
        sample('2026-12-09T10:03:00Z', 0.2),
        sample('2026-12-09T10:04:00Z', 0.3),
    ],
    settingsChanged: ['2026-12-09T10:01:30Z', '2026-12-09T10:03:30Z'],
};

const OBJECT: LatentObject = {
    name: HISTORY.object,
    kind: 'fx_vol_surface',
    state: 'running',
    health: 'green',
    reason: '',
    observedAt: '2026-12-09T10:04:00Z',
    watchedSince: '2026-12-09T09:00:00Z',
    values: sample('2026-12-09T10:04:00Z', 0.3).values,
    views: [],
    checks: [],
    changes: [],
};

function render(history: LatentHistory, object: LatentObject = OBJECT): string {
    const client = new QueryClient({ defaultOptions: { queries: { retry: false } } });
    client.setQueryData(['latent-history', object.name], history);
    return renderToStaticMarkup(
        <QueryClientProvider client={client}>
            <TranslationProvider>
                <LatentCompare object={object} />
            </TranslationProvider>
        </QueryClientProvider>,
    );
}

describe('the comparison of a latent object before and after a change', () => {
    it('offers the changes, the newest first, then the oldest sample', () => {
        expect(compareInstants(HISTORY)).toEqual([
            '2026-12-09T10:03:30Z',
            '2026-12-09T10:01:30Z',
            '2026-12-09T10:00:00Z',
        ]);
    });

    it('leaves out a change with no sample kept before it, such as the creation of the feed', () => {
        const created = { ...HISTORY, settingsChanged: ['2026-12-09T09:59:00Z'] };
        expect(compareInstants(created)).toEqual(['2026-12-09T10:00:00Z']);
    });

    it('draws the last sample before a change against the last one before the next change', () => {
        const comparison = comparisonAt(HISTORY, '2026-12-09T10:01:30Z');
        expect(comparison?.before.sampledAt).toBe('2026-12-09T10:01:00Z');
        expect(comparison?.after.sampledAt).toBe('2026-12-09T10:03:00Z');
    });

    it('draws the latest sample after the last change', () => {
        const comparison = comparisonAt(HISTORY, '2026-12-09T10:03:30Z');
        expect(comparison?.before.sampledAt).toBe('2026-12-09T10:03:00Z');
        expect(comparison?.after.sampledAt).toBe('2026-12-09T10:04:00Z');
    });

    it('places a sample by the instant it was graded from, not the minute it was kept', () => {
        const kept = '2026-12-09T10:01:00Z';
        const history: LatentHistory = {
            ...HISTORY,
            samples: [
                sample('2026-12-09T10:00:00Z', 0.1),
                { ...sample(kept, 0.2), observedAt: '2026-12-09T10:01:40Z' },
            ],
            settingsChanged: ['2026-12-09T10:01:30Z'],
        };
        const comparison = comparisonAt(history, '2026-12-09T10:01:30Z');
        expect(comparison?.before.sampledAt).toBe('2026-12-09T10:00:00Z');
        expect(comparison?.after.sampledAt).toBe(kept);
    });

    it('draws nothing when no sample was kept before the instant', () => {
        expect(comparisonAt(HISTORY, '2026-12-09T09:00:00Z')).toBeUndefined();
    });

    it('lists the values that moved, the largest move first', () => {
        const comparison = comparisonAt(HISTORY, '2026-12-09T10:01:30Z');
        expect(comparison).toBeDefined();
        if (comparison === undefined) return;
        const moves = largestMoves(comparison);
        expect(moves[0]).toEqual({ label: '1M ATM', before: 0.1, after: 0.2 });
        expect(moves).toHaveLength(3);
    });

    it('draws the newest change, the samples it compares, and a dashed before', () => {
        const html = render(HISTORY);
        expect(html).toContain('data-latent-compare="2026-12-09T10:03:30Z"');
        expect(html).toContain('stroke-dasharray="5 4"');
        expect(html).toContain('Before: 2026-12-09 10:03:00 UTC. After: 2026-12-09 10:04:00 UTC.');
    });

    it('says so when the history holds no sample on both sides', () => {
        const html = render({ ...HISTORY, samples: HISTORY.samples.slice(0, 1) });
        expect(html).toContain('The history holds no sample on both sides of a change yet.');
    });

    it('draws nothing for an object that states no value', () => {
        expect(render(HISTORY, { ...OBJECT, values: [] })).toBe('');
    });
});
