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

import { describe, expect, it } from 'vitest';
import { cubeOfGrid } from './irSurfacePlot.js';
import { expiryColour, smilePaths } from './SmileChart.js';

/**
 * The smiles a reader trusts: a higher volatility is drawn higher up the page,
 * and a cell the grid lacks breaks the line instead of drawing a zero.
 */

const FRAME = { x0: 0, x1: 100, y0: 0, y1: 100 };

function ys(path: string): readonly number[] {
    return [...path.matchAll(/[ML][\d.]+ ([\d.]+)/g)].map((match) => Number(match[1]));
}

describe('a two-axis surface as a cube', () => {
    it('reads each cell by expiry and strike, and keeps a hole a hole', () => {
        const cube = cubeOfGrid(
            ['1M', '1Y'],
            ['25P', 'ATM'],
            [
                [0.1, undefined],
                [0.12, 0.11],
            ],
        );

        expect(cube.at(1, 0, 0)).toBe(0.12);
        expect(cube.at(0, 1, 0)).toBeUndefined();
        expect(cube.min).toBe(0.1);
        expect(cube.max).toBe(0.12);
    });
});

describe('the smiles of a surface', () => {
    it('draws a higher volatility higher up the page', () => {
        const cube = cubeOfGrid(['1M'], ['25P', 'ATM', '25C'], [[0.12, 0.1, 0.11]]);
        const [line = ''] = smilePaths(cube, FRAME, 0.1, 0.12);
        const [put = 0, atm = 0, call = 0] = ys(line);

        expect(put).toBeLessThan(call);
        expect(call).toBeLessThan(atm);
    });

    it('breaks the line at a cell the grid lacks', () => {
        const cube = cubeOfGrid(['1M'], ['10P', '25P', 'ATM'], [[0.12, undefined, 0.1]]);
        const [line = ''] = smilePaths(cube, FRAME, 0.1, 0.12);

        expect(line.match(/M/g)?.length).toBe(2);
        expect(line).not.toContain('L');
    });
});

describe('the colours of the smiles', () => {
    it('gives every expiry of a dense surface a hue of its own', () => {
        const hues = Array.from({ length: 13 }, (_, row) => expiryColour(row, 13));

        expect(new Set(hues).size).toBe(13);
    });
});
