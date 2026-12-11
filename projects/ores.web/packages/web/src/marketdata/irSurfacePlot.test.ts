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
import type { PublishedIrSurfaceGrid } from '../api/client.js';
import {
    DEFAULT_VIEW,
    boxOf,
    colourOf,
    cubeOf,
    fitter,
    meshOf,
    project,
    shareOf,
    ticksOf,
} from './irSurfacePlot.js';

const EXPIRIES = ['1M', '3M', '6M', '1Y', '2Y', '3Y', '5Y', '7Y', '10Y'];
const TERMS = ['2Y', '5Y', '10Y', '30Y'];
const LEVELS = ['-2', '-1', 'ATM', '+1', '+2'];

/** A surface with a level that rises with the expiry and the level, and no holes. */
function surface(): PublishedIrSurfaceGrid {
    const points = EXPIRIES.flatMap((expiry, i) =>
        TERMS.flatMap((term, j) =>
            LEVELS.map((level, k) => ({
                expiry,
                term,
                strike_level: level,
                volatility: 0.008 + i * 0.0001 + j * 0.00002 + k * 0.00002,
            })),
        ),
    );
    return {
        blueprint_name: 'USD-SWAPTION',
        model: 'normal_essvi',
        publish_request_id: 'request-1',
        as_of: '2026-12-01T23:46:23Z',
        series_id: 'series-1',
        published_at: '2026-12-01T23:46:24Z',
        published_by: 'ores_marketdata_service',
        superseded_at: null,
        expiries: EXPIRIES,
        terms: TERMS,
        strike_levels: LEVELS,
        points,
    };
}

describe('the surface a published record holds', () => {
    it('reads a cell by its three axes, and a hole as absent rather than as nought', () => {
        const cube = cubeOf(surface());
        expect(cube.at(0, 0, 0)).toBeCloseTo(0.008, 10);
        expect(cube.at(8, 3, 4)).toBeCloseTo(0.008 + 8 * 0.0001 + 3 * 0.00002 + 4 * 0.00002, 10);
        expect(cube.at(9, 0, 0)).toBeUndefined();
        expect(cube.at(0, 0, 9)).toBeUndefined();
    });

    it('states the range the colour and the height are read against', () => {
        const cube = cubeOf(surface());
        expect(cube.min).toBeCloseTo(0.008, 10);
        expect(cube.max).toBeCloseTo(0.008 + 8 * 0.0001 + 3 * 0.00002 + 4 * 0.00002, 10);
        expect(shareOf(cube, cube.min)).toBe(0);
        expect(shareOf(cube, cube.max)).toBe(1);
    });
});

describe('the projection', () => {
    it('draws a higher volatility higher up the page', () => {
        const lower = project(0.5, 0.5, 0, DEFAULT_VIEW);
        const higher = project(0.5, 0.5, 0.62, DEFAULT_VIEW);
        expect(higher.sy).toBeGreaterThan(lower.sy);
    });

    it('keeps that direction once the box is fitted to the viewport', () => {
        const screen = fitter(DEFAULT_VIEW, 1000, 560);
        const low = screen(0.5, 0.5, 0);
        const high = screen(0.5, 0.5, 0.62);
        expect(high[1]).toBeLessThan(low[1]);
    });
});

describe('one strike level as a plane', () => {
    it('fills every cell the fit states', () => {
        const cube = cubeOf(surface());
        const mesh = meshOf(cube, 2, fitter(DEFAULT_VIEW, 1000, 560), DEFAULT_VIEW);
        expect(mesh.quads).toHaveLength((EXPIRIES.length - 1) * (TERMS.length - 1));
        expect(mesh.wires).toHaveLength(EXPIRIES.length + TERMS.length);
    });

    it('leaves a cell the fit did not state out of the plane', () => {
        const holed = surface();
        const cube = cubeOf({
            ...holed,
            points: holed.points.filter(
                (point) =>
                    !(point.expiry === '2Y' && point.term === '5Y' && point.strike_level === 'ATM'),
            ),
        });
        const mesh = meshOf(cube, 2, fitter(DEFAULT_VIEW, 1000, 560), DEFAULT_VIEW);
        expect(mesh.quads).toHaveLength((EXPIRIES.length - 1) * (TERMS.length - 1) - 4);
    });

    it('paints the far cells before the near ones', () => {
        const cube = cubeOf(surface());
        const mesh = meshOf(cube, 2, fitter(DEFAULT_VIEW, 1000, 560), DEFAULT_VIEW);
        const depths = mesh.quads.map((quad) => quad.depth);
        expect(depths).toEqual([...depths].sort((a, b) => b - a));
    });

    it('colours the coldest cell cold and the warmest cell warm', () => {
        expect(colourOf(0)).toBe('rgb(48,63,138)');
        expect(colourOf(1)).toBe('rgb(192,132,252)');
    });
});

describe('the box the plane sits in', () => {
    it('draws twelve edges and hides the three that meet at the far corner', () => {
        const edges = boxOf(fitter(DEFAULT_VIEW, 1000, 560), DEFAULT_VIEW);
        expect(edges).toHaveLength(12);
        expect(edges.filter((edge) => edge.hidden)).toHaveLength(3);
    });

    it('labels the two market ladders, keeping their shared corner apart', () => {
        const cube = cubeOf(surface());
        const ticks = ticksOf(cube, fitter(DEFAULT_VIEW, 1000, 560));
        expect(ticks).toHaveLength(EXPIRIES.length + TERMS.length);
        expect(ticks[0]?.label).toBe('1M');
        expect(ticks[EXPIRIES.length]?.label).toBe('2Y');
        expect(ticks[0]?.at).not.toEqual(ticks[EXPIRIES.length]?.at);
    });
});
