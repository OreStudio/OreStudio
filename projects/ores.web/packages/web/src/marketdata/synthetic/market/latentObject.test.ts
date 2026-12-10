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
import { describe, expect, it } from 'vitest';
import type { LatentObject } from '../../../api/client.js';
import { failsByPart, failsOfValue, hourSpans } from './LatentObjectPage.js';
import { pointLine, turnRows } from './LatentTraceTab.js';

const AS_OF = '2026-12-08T19:00:00Z';
const at = (text: string): number => Date.parse(text);
const RANGE = { code: 'range', grade: 'green', reason: '', where: [] } as const;

describe('the last hour of a check', () => {
    it('is one span of the present grade when the grade did not change', () => {
        expect(hourSpans(RANGE, [], '2026-12-08T12:00:00Z', AS_OF)).toEqual([
            { grade: 'green', from: at('2026-12-08T18:00:00Z'), to: at(AS_OF) },
        ]);
    });

    it('walks the changes of its own check, from the grade before the first', () => {
        const changes = [
            { at: '2026-12-08T18:40:00Z', code: 'range', grade: 'green', reason: '', from: 'red' },
            { at: '2026-12-08T18:20:00Z', code: 'range', grade: 'red', reason: 'x', from: 'green' },
            {
                at: '2026-12-08T18:30:00Z',
                code: 'motion',
                grade: 'amber',
                reason: 'y',
                from: 'green',
            },
        ] as const;
        expect(hourSpans(RANGE, changes, '2026-12-08T12:00:00Z', AS_OF)).toEqual([
            { grade: 'green', from: at('2026-12-08T18:00:00Z'), to: at('2026-12-08T18:20:00Z') },
            { grade: 'red', from: at('2026-12-08T18:20:00Z'), to: at('2026-12-08T18:40:00Z') },
            { grade: 'green', from: at('2026-12-08T18:40:00Z'), to: at(AS_OF) },
        ]);
    });

    it('has no grade before the generator held the object', () => {
        expect(hourSpans(RANGE, [], '2026-12-08T18:45:00Z', AS_OF)).toEqual([
            { grade: 'none', from: at('2026-12-08T18:00:00Z'), to: at('2026-12-08T18:45:00Z') },
            { grade: 'green', from: at('2026-12-08T18:45:00Z'), to: at(AS_OF) },
        ]);
    });

    it('is empty when the read states no instant', () => {
        expect(hourSpans(RANGE, [], '', '')).toEqual([]);
    });
});

describe('the parts of an object a check fails on', () => {
    const checks: LatentObject['checks'] = [
        { code: 'butterfly', grade: 'red', reason: 'r', where: ['1W'] },
        { code: 'range', grade: 'red', reason: 'r', where: ['1M ATM'] },
        { code: 'views', grade: 'green', reason: '', where: ['lseg'] },
    ];
    const parts = failsByPart(checks);

    it('names a value by its label, or by the expiry its label starts with', () => {
        expect(failsOfValue('1W ATM', parts).map((check) => check.code)).toEqual(['butterfly']);
        expect(failsOfValue('1M ATM', parts).map((check) => check.code)).toEqual(['range']);
        expect(failsOfValue('1Y ATM', parts)).toEqual([]);
    });

    it('names a value with a label of one word by that label alone', () => {
        const curve = failsByPart([{ code: 'range', grade: 'red', reason: 'r', where: ['10Y'] }]);
        expect(failsOfValue('10Y', curve).map((check) => check.code)).toEqual(['range']);
        expect(failsOfValue('1Y', curve)).toEqual([]);
    });

    it('leaves out a check that is green', () => {
        expect(parts.has('lseg')).toBe(false);
    });
});

describe('the line of a point over the hour', () => {
    const frame = { x0: 0, x1: 100, y0: 0, y1: 10 };
    const start = at('2026-12-08T18:00:00Z');
    const end = at(AS_OF);

    it('steps from each value to the next and runs the last to the end of the hour', () => {
        const points = [
            { at: '2026-12-08T18:00:00Z', value: 1 },
            { at: '2026-12-08T18:30:00Z', value: 2 },
        ];
        expect(pointLine(points, start, end, frame)).toBe('M0,10H50V0H100');
    });

    it('draws a point that did not move across the middle', () => {
        expect(pointLine([{ at: '2026-12-08T18:15:00Z', value: 3 }], start, end, frame)).toBe(
            'M25,5H100',
        );
    });

    it('leaves out the values outside the hour, and draws nothing without one', () => {
        expect(pointLine([{ at: '2026-12-08T17:00:00Z', value: 3 }], start, end, frame)).toBe('');
        expect(pointLine([], start, end, frame)).toBe('');
    });
});

describe('the points of a turn from green', () => {
    it('pairs each point at both samples, in the order of the bad one', () => {
        const rows = turnRows({
            lastGoodAt: '2026-12-08T18:00:00Z',
            firstBadAt: '2026-12-08T18:00:10Z',
            lastGood: [
                { label: '1Y', value: 0.01 },
                { label: '6M', value: 0.02 },
            ],
            firstBad: [
                { label: '6M', value: 0.03 },
                { label: '2Y', value: 0.04 },
            ],
            failed: [],
        });
        expect(rows).toEqual([
            { label: '6M', good: 0.02, bad: 0.03 },
            { label: '2Y', good: undefined, bad: 0.04 },
            { label: '1Y', good: 0.01, bad: undefined },
        ]);
    });
});
