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

import type { PublishedIrSurfaceGrid } from '../api/client.js';

/**
 * The geometry an interest rate surface is drawn with.
 *
 * A swaption quotes an expiry, an underlying term and a strike level, so the
 * volatility is a fourth number and no picture holds all four. Every reading here
 * fixes the level or fixes the expiry and draws the rest, and the geometry is pure
 * so the one thing a reader must be able to trust — that a higher volatility is
 * drawn higher up the page — is asserted by a test rather than by an eye.
 */

/** The angles a reader turns the picture to. */
export interface View {
    readonly yaw: number;
    readonly pitch: number;
}

export const DEFAULT_VIEW: View = { yaw: 36, pitch: 26 };

/** How tall the volatility axis is against the two market axes. */
const HEIGHT_Z = 0.62;

/** How strongly the far side of the box recedes. */
const PERSPECTIVE = 0.3;

/** A point of the box in screen space, with the depth the painting order needs. */
export interface Projected {
    readonly sx: number;
    readonly sy: number;
    readonly depth: number;
}

/**
 * The cube a published surface holds: its three ladders and the cell at each.
 *
 * A cell the fit did not state is absent rather than nought, so a hole is drawn as
 * a hole and never as a volatility of zero.
 */
export interface IrCube {
    readonly expiries: readonly string[];
    readonly terms: readonly string[];
    readonly levels: readonly string[];
    readonly at: (expiry: number, term: number, level: number) => number | undefined;
    readonly min: number;
    readonly max: number;
}

export function cubeOf(surface: PublishedIrSurfaceGrid): IrCube {
    const cells = new Map<string, number>();
    for (const point of surface.points) {
        cells.set(`${point.expiry}|${point.term}|${point.strike_level}`, point.volatility);
    }
    const values = [...cells.values()];
    return {
        expiries: surface.expiries,
        terms: surface.terms,
        levels: surface.strike_levels,
        at: (expiry, term, level) =>
            cells.get(
                `${surface.expiries[expiry] ?? ''}|${surface.terms[term] ?? ''}|${
                    surface.strike_levels[level] ?? ''
                }`,
            ),
        min: values.length === 0 ? 0 : Math.min(...values),
        max: values.length === 0 ? 0 : Math.max(...values),
    };
}

/**
 * A two-axis surface as a cube of one level: an FX surface of expiries by
 * strikes, for one. A cell the grid lacks stays a hole.
 */
export function cubeOfGrid(
    rows: readonly string[],
    columns: readonly string[],
    cells: readonly (readonly (number | undefined)[])[],
): IrCube {
    const values = cells.flat().filter((value): value is number => value !== undefined);
    return {
        expiries: rows,
        terms: columns,
        levels: [''],
        at: (row, column, level) => (level === 0 ? cells[row]?.[column] : undefined),
        min: values.length === 0 ? 0 : Math.min(...values),
        max: values.length === 0 ? 0 : Math.max(...values),
    };
}

/** Where a point of the box lands, and how deep it is. */
export function project(x: number, y: number, z: number, view: View): Projected {
    const yaw = (view.yaw * Math.PI) / 180;
    const pitch = (view.pitch * Math.PI) / 180;
    const x1 = x * Math.cos(yaw) - y * Math.sin(yaw);
    const y1 = x * Math.sin(yaw) + y * Math.cos(yaw);
    const depth = y1 * Math.cos(pitch) + z * Math.sin(pitch);
    const persp = 1 / (1 + PERSPECTIVE * depth);
    return {
        sx: x1 * persp,
        sy: (y1 * Math.sin(pitch) + z * Math.cos(pitch)) * persp,
        depth,
    };
}

/** A screen point in the viewport. */
export type Point = readonly [number, number];

/** How a point of the box is drawn: fitted to the viewport on every angle. */
export type Screen = (x: number, y: number, z: number) => Point;

/**
 * The projection fitted to the viewport, then shrunk and shifted.
 *
 * The box is fitted on every angle so a turned picture fills the frame instead of
 * leaving it, and the shift is what lets five stacked levels fit where one fits.
 */
export function fitter(
    view: View,
    width: number,
    height: number,
    options: { readonly shrink?: number; readonly shift?: readonly [number, number] } = {},
): Screen {
    const shrink = options.shrink ?? 1;
    const shift = options.shift ?? [0, 0];
    const xs: number[] = [];
    const ys: number[] = [];
    for (const xi of [0, 1]) {
        for (const yi of [0, 1]) {
            for (const zi of [0, 1]) {
                const p = project(xi, yi, zi * HEIGHT_Z, view);
                xs.push(p.sx);
                ys.push(p.sy);
            }
        }
    }
    const minX = Math.min(...xs);
    const maxX = Math.max(...xs);
    const minY = Math.min(...ys);
    const maxY = Math.max(...ys);
    const margin = 46;
    const scale =
        shrink *
        Math.min(
            (width - 2 * margin) / (maxX - minX || 1),
            (height - 2 * margin) / (maxY - minY || 1),
        );
    const cx = (minX + maxX) / 2;
    const cy = (minY + maxY) / 2;
    return (x, y, z) => {
        const p = project(x, y, z, view);
        return [
            width / 2 + (shift[0] ?? 0) + (p.sx - cx) * scale,
            height / 2 + (shift[1] ?? 0) - (p.sy - cy) * scale,
        ];
    };
}

/** A cell as a fraction of the surface's own range, which the colour and the height read. */
export function shareOf(cube: IrCube, value: number): number {
    return cube.max === cube.min ? 0.5 : (value - cube.min) / (cube.max - cube.min);
}

/** Where a volatility sits on the height axis, as a fraction of the box. */
export function liftOf(cube: IrCube, value: number): number {
    return shareOf(cube, value) * HEIGHT_Z;
}

/** One filled cell of a level's plane, and how deep it sits. */
export interface Quad {
    readonly points: readonly Point[];
    readonly value: number;
    readonly depth: number;
}

/** The wires of one level: one line per expiry and one per term. */
export interface Mesh {
    readonly quads: readonly Quad[];
    readonly wires: readonly (readonly Point[])[];
}

/**
 * One strike level as a plane, painted far to near.
 *
 * A cell the fit did not state is left out of the plane rather than drawn flat, so
 * a hole stays visible instead of reading as a cheap point on the surface.
 */
export function meshOf(cube: IrCube, level: number, screen: Screen, view: View): Mesh {
    const rows = cube.expiries.length;
    const columns = cube.terms.length;
    const corner = (
        expiry: number,
        term: number,
    ): readonly [number, number, number] | undefined => {
        const value = cube.at(expiry, term, level);
        if (value === undefined) return undefined;
        return [
            rows === 1 ? 0.5 : expiry / (rows - 1),
            columns === 1 ? 0.5 : term / (columns - 1),
            liftOf(cube, value),
        ];
    };
    const quads: Quad[] = [];
    for (let expiry = 0; expiry + 1 < rows; expiry++) {
        for (let term = 0; term + 1 < columns; term++) {
            const corners = [
                corner(expiry, term),
                corner(expiry + 1, term),
                corner(expiry + 1, term + 1),
                corner(expiry, term + 1),
            ];
            if (corners.some((c) => c === undefined)) continue;
            const four = corners as readonly (readonly [number, number, number])[];
            const depth =
                four.reduce((sum, [x, y, z]) => sum + project(x, y, z, view).depth, 0) / 4;
            const values = [
                cube.at(expiry, term, level),
                cube.at(expiry + 1, term, level),
                cube.at(expiry + 1, term + 1, level),
                cube.at(expiry, term + 1, level),
            ].filter((v): v is number => v !== undefined);
            quads.push({
                points: four.map(([x, y, z]) => screen(x, y, z)),
                value: values.reduce((sum, v) => sum + v, 0) / values.length,
                depth,
            });
        }
    }
    quads.sort((a, b) => b.depth - a.depth);
    const wires: (readonly Point[])[] = [];
    for (let expiry = 0; expiry < rows; expiry++) {
        const line = [];
        for (let term = 0; term < columns; term++) {
            const c = corner(expiry, term);
            if (c === undefined) continue;
            line.push(screen(c[0], c[1], c[2]));
        }
        if (line.length > 1) wires.push(line);
    }
    for (let term = 0; term < columns; term++) {
        const line = [];
        for (let expiry = 0; expiry < rows; expiry++) {
            const c = corner(expiry, term);
            if (c === undefined) continue;
            line.push(screen(c[0], c[1], c[2]));
        }
        if (line.length > 1) wires.push(line);
    }
    return { quads, wires };
}

/** A line of the box a surface sits in. */
export interface BoxEdge {
    readonly from: Point;
    readonly to: Point;
    readonly hidden: boolean;
}

/**
 * The twelve edges of the box, the three that meet at the far corner marked hidden.
 *
 * The hidden corner is the one furthest from the eye, so a turned box says which
 * side is behind instead of drawing all twelve edges as if they were in front.
 */
export function boxOf(screen: Screen, view: View): readonly BoxEdge[] {
    const pairs: readonly (readonly [number, number, number])[][] = [
        [
            [0, 0, 0],
            [1, 0, 0],
        ],
        [
            [0, 0, 0],
            [0, 1, 0],
        ],
        [
            [0, 0, 0],
            [0, 0, 1],
        ],
        [
            [1, 0, 0],
            [1, 1, 0],
        ],
        [
            [0, 1, 0],
            [1, 1, 0],
        ],
        [
            [1, 0, 0],
            [1, 0, 1],
        ],
        [
            [0, 1, 0],
            [0, 1, 1],
        ],
        [
            [1, 1, 0],
            [1, 1, 1],
        ],
        [
            [0, 0, 1],
            [1, 0, 1],
        ],
        [
            [0, 0, 1],
            [0, 1, 1],
        ],
        [
            [1, 0, 1],
            [1, 1, 1],
        ],
        [
            [0, 1, 1],
            [1, 1, 1],
        ],
    ];
    let far = '';
    let farDepth = -Infinity;
    for (const xi of [0, 1]) {
        for (const yi of [0, 1]) {
            for (const zi of [0, 1]) {
                const depth = project(xi, yi, zi * HEIGHT_Z, view).depth;
                if (depth > farDepth) {
                    farDepth = depth;
                    far = `${xi}${yi}${zi}`;
                }
            }
        }
    }
    return pairs.map(([a, b]) => {
        const from = a as readonly [number, number, number];
        const to = b as readonly [number, number, number];
        return {
            from: screen(from[0], from[1], from[2] * HEIGHT_Z),
            to: screen(to[0], to[1], to[2] * HEIGHT_Z),
            hidden: from.join('') === far || to.join('') === far,
        };
    });
}

/** A market axis tick: where it sits and what it reads. */
export interface Tick {
    readonly at: Point;
    readonly label: string;
}

/**
 * The ticks of the two market axes, on the two bottom edges nearest the eye.
 *
 * The first tick of each ladder sits on the corner the ladders share, so those two
 * are slid along their own edge and never land on top of one another.
 */
export function ticksOf(cube: IrCube, screen: Screen): readonly Tick[] {
    const rows = cube.expiries.length;
    const columns = cube.terms.length;
    const bottom = [
        { xi: 0, yi: 0 },
        { xi: 1, yi: 0 },
        { xi: 0, yi: 1 },
        { xi: 1, yi: 1 },
    ].map((corner) => ({ ...corner, p: screen(corner.xi, corner.yi, 0) }));
    const near = bottom.reduce((a, b) => (b.p[1] > a.p[1] ? b : a));
    const centre = screen(0.5, 0.5, 0);
    const outFrom = (p: Point): Point => {
        const dx = p[0] - centre[0];
        const dy = p[1] - centre[1];
        const len = Math.hypot(dx, dy) || 1;
        return [dx / len, dy / len];
    };
    const expiryAt = (i: number): Point =>
        screen(near.xi === 0 ? i / (rows - 1) : 1 - i / (rows - 1), near.yi, 0);
    const termAt = (i: number): Point =>
        screen(near.xi, near.yi === 0 ? i / (columns - 1) : 1 - i / (columns - 1), 0);
    const along = (a: Point, b: Point): Point => {
        const dx = b[0] - a[0];
        const dy = b[1] - a[1];
        const len = Math.hypot(dx, dy) || 1;
        return [dx / len, dy / len];
    };
    const place = (p: Point, slide: Point | undefined): Point => {
        const [ox, oy] = outFrom(p);
        return [
            p[0] + ox * 17 + (slide ? slide[0] * 17 : 0),
            p[1] + oy * 17 + (slide ? slide[1] * 17 : 0),
        ];
    };
    const expirySlide = rows > 1 ? along(expiryAt(0), expiryAt(1)) : undefined;
    const termSlide = columns > 1 ? along(termAt(0), termAt(1)) : undefined;
    const ticks: Tick[] = [];
    cube.expiries.forEach((expiry, i) => {
        ticks.push({ at: place(expiryAt(i), i === 0 ? expirySlide : undefined), label: expiry });
    });
    cube.terms.forEach((term, i) => {
        ticks.push({ at: place(termAt(i), i === 0 ? termSlide : undefined), label: term });
    });
    return ticks;
}

/** The colour a cell is drawn in, from the surface's coldest to its warmest. */
export function colourOf(share: number): string {
    const cold: readonly [number, number, number] = [0x30, 0x3f, 0x8a];
    const middle: readonly [number, number, number] = [0x58, 0xa6, 0xff];
    const warm: readonly [number, number, number] = [0xc0, 0x84, 0xfc];
    const [a, b, k] =
        share < 0.5 ? [cold, middle, share / 0.5] : [middle, warm, (share - 0.5) / 0.5];
    const mixed = a.map((v, i) => Math.round(v + ((b[i] ?? v) - v) * k));
    return `rgb(${mixed.join(',')})`;
}
