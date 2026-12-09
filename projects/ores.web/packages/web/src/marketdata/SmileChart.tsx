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

import type { ReactNode } from 'react';
import type { IrCube } from './irSurfacePlot.js';

/**
 * The smiles of a surface: one line for each expiry, drawn across the strikes,
 * every expiry on one scale so a steeper smile looks steeper. A second surface
 * drawn dashed over the first is how a change is read against what it changed.
 */

/** One surface the chart draws, and whether it is the one compared against. */
export interface SmileSet {
    readonly cube: IrCube;
    readonly dashed?: boolean;
}

/** The lines of a surface in the frame given, one for each expiry. A hole breaks a line. */
export function smilePaths(
    cube: IrCube,
    frame: { readonly x0: number; readonly x1: number; readonly y0: number; readonly y1: number },
    low: number,
    high: number,
): readonly string[] {
    const span = high - low || 1;
    const across = Math.max(1, cube.terms.length - 1);
    return cube.expiries.map((_, row) => {
        let path = '';
        let broken = true;
        cube.terms.forEach((__, column) => {
            const value = cube.at(row, column, 0);
            if (value === undefined) {
                broken = true;
                return;
            }
            const x = frame.x0 + ((frame.x1 - frame.x0) * column) / across;
            const y = frame.y1 - ((frame.y1 - frame.y0) * (value - low)) / span;
            path += `${broken ? 'M' : 'L'}${x.toFixed(1)} ${y.toFixed(1)} `;
            broken = false;
        });
        return path.trim();
    });
}

/**
 * The colour of an expiry's line, from the shortest expiry to the longest. The
 * hues spread over the expiries the surface holds, so no two lines share one.
 */
export function expiryColour(row: number, count: number): string {
    const step = count > 1 ? 300 / (count - 1) : 0;
    return `hsl(${Math.round(30 + row * step) % 360} 55% 62%)`;
}

function rangeOf(sets: readonly SmileSet[]): readonly [number, number] {
    const lows = sets.map((set) => set.cube.min);
    const highs = sets.map((set) => set.cube.max);
    const low = Math.min(...lows);
    const high = Math.max(...highs);
    const pad = (high - low) * 0.06 || Math.abs(high) * 0.02 || 0.001;
    return [low - pad, high + pad];
}

const WIDTH = 640;
const HEIGHT = 300;
const LEFT = 52;
const RIGHT = 14;
const TOP = 14;
const BOTTOM = 30;

/** The smiles of one surface, or of a surface and the one it is read against. */
export function SmileChart({
    sets,
    label,
    format = (value) => `${(value * 100).toFixed(1)}%`,
}: {
    readonly sets: readonly SmileSet[];
    readonly label: string;
    readonly format?: (value: number) => string;
}): ReactNode {
    const [first] = sets;
    if (first === undefined || first.cube.terms.length === 0) return null;
    const [low, high] = rangeOf(sets);
    const frame = { x0: LEFT, x1: WIDTH - RIGHT, y0: TOP, y1: HEIGHT - BOTTOM };
    const across = Math.max(1, first.cube.terms.length - 1);
    return (
        <figure className="space-y-2">
            <svg
                viewBox={`0 0 ${WIDTH} ${HEIGHT}`}
                className="w-full"
                role="img"
                aria-label={label}
            >
                {[0, 0.25, 0.5, 0.75, 1].map((share) => {
                    const y = frame.y1 - (frame.y1 - frame.y0) * share;
                    return (
                        <g key={share}>
                            <line
                                x1={frame.x0}
                                x2={frame.x1}
                                y1={y}
                                y2={y}
                                stroke="var(--color-line-subtle)"
                            />
                            <text
                                x={frame.x0 - 6}
                                y={y + 3}
                                textAnchor="end"
                                fontSize={10}
                                fill="var(--color-ink-faint)"
                            >
                                {format(low + (high - low) * share)}
                            </text>
                        </g>
                    );
                })}
                {first.cube.terms.map((term, column) => (
                    <text
                        key={term}
                        x={frame.x0 + ((frame.x1 - frame.x0) * column) / across}
                        y={HEIGHT - 10}
                        textAnchor="middle"
                        fontSize={10}
                        fill="var(--color-ink-faint)"
                        fontFamily="ui-monospace, Menlo, monospace"
                    >
                        {term}
                    </text>
                ))}
                {sets.map((set, index) =>
                    smilePaths(set.cube, frame, low, high).map((path, row) =>
                        path === '' ? null : (
                            <path
                                key={`${index}-${row}`}
                                d={path}
                                fill="none"
                                stroke={
                                    set.dashed === true
                                        ? 'var(--color-ink-muted)'
                                        : expiryColour(row, first.cube.expiries.length)
                                }
                                strokeWidth={set.dashed === true ? 1.2 : 1.6}
                                strokeDasharray={set.dashed === true ? '5 4' : undefined}
                                data-smile={set.cube.expiries[row]}
                            />
                        ),
                    ),
                )}
            </svg>
            <figcaption className="flex flex-wrap gap-3 text-xs text-ink-faint">
                {first.cube.expiries.map((expiry, row) => (
                    <span key={expiry} className="inline-flex items-center gap-1">
                        <i
                            className="inline-block h-0.5 w-3"
                            style={{ background: expiryColour(row, first.cube.expiries.length) }}
                        />
                        {expiry}
                    </span>
                ))}
            </figcaption>
        </figure>
    );
}
