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

import { useRef, useState, type ReactNode } from 'react';
import { useTranslation } from '../i18n/Provider.js';
import { CellSign, marksAt, type CellMarks } from './cellMarks.js';
import {
    DEFAULT_VIEW,
    boxOf,
    colourOf,
    fitter,
    liftOf,
    meshOf,
    shareOf,
    ticksOf,
    type IrCube,
    type View,
} from './irSurfacePlot.js';

/**
 * The four readings of one interest rate surface.
 *
 * Each fixes one axis and draws the rest: the ladder the numbers, the skew the
 * slope, the surface the shape, the cube the level axis. They take the cube rather
 * than the surface, so a reading can be drawn on its own.
 */

/** A volatility as this asset class quotes it: basis points of normal volatility. */
function bp(value: number): string {
    return (value * 10000).toFixed(1);
}

/** The distance of a strike level from the money, in standard deviations, when it is a number. */
function distanceOf(level: string): number | undefined {
    if (level === 'ATM') return 0;
    const value = Number(level);
    return Number.isFinite(value) ? value : undefined;
}

/** The slope of one line: bp per standard deviation, between its two stated ends. */
export function slopeOf(
    values: readonly (number | undefined)[],
    levels: readonly string[],
): string {
    const pairs = values
        .map((value, index) => ({ value, distance: distanceOf(levels[index] ?? '') }))
        .filter(
            (pair): pair is { value: number; distance: number } =>
                pair.value !== undefined && pair.distance !== undefined,
        );
    if (pairs.length < 2) return '0.0';
    const first = pairs[0];
    const last = pairs[pairs.length - 1];
    if (first === undefined || last === undefined) return '0.0';
    const span = last.distance - first.distance;
    if (span === 0) return '0.0';
    return Math.abs(((last.value - first.value) / span) * 10000).toFixed(1);
}

/**
 * The angles a reader turns the picture to.
 *
 * A surface is read by turning it, so the drag, the arrow keys and a double-click
 * all move the same state and the picture redraws in place.
 */
function useTurning() {
    const [view, setView] = useState<View>(DEFAULT_VIEW);
    const drag = useRef<{ readonly x: number; readonly y: number } | null>(null);
    return {
        view,
        handlers: {
            onPointerDown: (event: React.PointerEvent<HTMLDivElement>) => {
                drag.current = { x: event.clientX, y: event.clientY };
                event.currentTarget.setPointerCapture?.(event.pointerId);
            },
            onPointerMove: (event: React.PointerEvent<HTMLDivElement>) => {
                const from = drag.current;
                if (from === null) return;
                setView((current) => ({
                    yaw: (((current.yaw + (event.clientX - from.x) * 0.4) % 360) + 360) % 360,
                    pitch: Math.max(
                        -10,
                        Math.min(80, current.pitch + (event.clientY - from.y) * 0.3),
                    ),
                }));
                drag.current = { x: event.clientX, y: event.clientY };
            },
            onPointerUp: () => {
                drag.current = null;
            },
            onPointerCancel: () => {
                drag.current = null;
            },
            onDoubleClick: () => setView(DEFAULT_VIEW),
            onKeyDown: (event: React.KeyboardEvent<HTMLDivElement>) => {
                const step = event.shiftKey ? 12 : 3;
                if (event.key === 'ArrowLeft')
                    setView((v) => ({ ...v, yaw: (v.yaw - step + 360) % 360 }));
                else if (event.key === 'ArrowRight')
                    setView((v) => ({ ...v, yaw: (v.yaw + step) % 360 }));
                else if (event.key === 'ArrowUp')
                    setView((v) => ({ ...v, pitch: Math.min(80, v.pitch + step) }));
                else if (event.key === 'ArrowDown')
                    setView((v) => ({ ...v, pitch: Math.max(-10, v.pitch - step) }));
                else return;
                event.preventDefault();
            },
        },
    };
}

/** One strike level, expiries as rows and terms as columns. */
export function LadderReading({
    cube,
    level,
    marks,
}: {
    readonly cube: IrCube;
    readonly level: number;
    /** The cells the measures of the surface doubt, by expiry and term. */
    readonly marks: CellMarks;
}): ReactNode {
    const { t } = useTranslation();
    return (
        <div className="space-y-2">
            <p className="text-sm text-ink-muted">{t('marketdata.irSurfaces.ladderLead')}</p>
            <div className="overflow-x-auto">
                <table className="w-full text-sm">
                    <thead className="text-left text-xs text-ink-faint">
                        <tr>
                            <th className="py-1 pr-4 font-normal">
                                {t('marketdata.surfaces.expiry')}
                            </th>
                            {cube.terms.map((term) => (
                                <th
                                    key={term}
                                    className="py-1 pr-4 text-right font-mono font-normal"
                                >
                                    {term}
                                </th>
                            ))}
                        </tr>
                    </thead>
                    <tbody className="divide-y divide-line-subtle">
                        {cube.expiries.map((expiry, row) => (
                            <tr key={expiry}>
                                <th className="py-2 pr-4 text-left font-mono font-normal">
                                    {expiry}
                                </th>
                                {cube.terms.map((term, column) => {
                                    const value = cube.at(row, column, level);
                                    return (
                                        <td key={term} className="py-2 pr-4 text-right font-mono">
                                            {value === undefined ? (
                                                <span className="text-ink-faint">—</span>
                                            ) : (
                                                bp(value)
                                            )}
                                            <CellSign
                                                marks={marksAt(marks, `${expiry} x ${term}`)}
                                            />
                                        </td>
                                    );
                                })}
                            </tr>
                        ))}
                    </tbody>
                </table>
            </div>
        </div>
    );
}

/** One expiry across its terms, every level on one scale so a steeper line looks steeper. */
export function SkewReading({
    cube,
    level,
}: {
    readonly cube: IrCube;
    readonly level: number;
}): ReactNode {
    const { t } = useTranslation();
    const [expiry, setExpiry] = useState(() => Math.max(0, Math.floor(cube.expiries.length / 2)));
    // One scale for the whole cube, not one per expiry: a scale fitted to the
    // chosen expiry stretches every expiry to the same height, which flattens a
    // steeper short end into an identical-looking line.
    const lines = { min: cube.min, max: cube.max };
    const width = 620;
    const height = 96;
    const pad = 28;
    const xs = cube.levels.map(
        (_, index) => pad + (index * (width - 2 * pad)) / Math.max(1, cube.levels.length - 1),
    );
    const yOf = (value: number) =>
        height -
        pad -
        (lines.max === lines.min ? 0.5 : (value - lines.min) / (lines.max - lines.min)) *
            (height - 2 * pad);
    return (
        <div className="space-y-3">
            <p className="text-sm text-ink-muted">{t('marketdata.irSurfaces.skewLead')}</p>
            <div className="flex flex-wrap items-center gap-2">
                <span className="text-xs text-ink-faint">{t('marketdata.surfaces.expiry')}</span>
                {cube.expiries.map((label, index) => (
                    <button
                        key={label}
                        type="button"
                        aria-pressed={index === expiry}
                        onClick={() => setExpiry(index)}
                        className={
                            index === expiry
                                ? 'rounded border border-accent px-2 py-1 text-sm'
                                : 'rounded border border-line px-2 py-1 text-sm text-ink-muted hover:text-ink'
                        }
                    >
                        {label}
                    </button>
                ))}
            </div>
            <div className="space-y-2">
                {cube.terms.map((term, column) => {
                    const values = cube.levels.map((_, index) => cube.at(expiry, column, index));
                    const points: (readonly [number, number])[] = [];
                    values.forEach((value, index) => {
                        if (value === undefined) return;
                        points.push([xs[index] ?? 0, yOf(value)]);
                    });
                    const path = points
                        .map(
                            ([x, y], index) =>
                                `${index === 0 ? 'M' : 'L'}${x.toFixed(1)},${y.toFixed(1)}`,
                        )
                        .join(' ');
                    return (
                        <div
                            key={term}
                            className="rounded-md border border-line-subtle bg-surface p-2"
                        >
                            <svg
                                viewBox={`0 0 ${width} ${height}`}
                                style={{
                                    width: '100%',
                                    maxWidth: `${width}px`,
                                    display: 'block',
                                    margin: '0 auto',
                                }}
                                role="img"
                                aria-label={`${cube.expiries[expiry] ?? ''} by ${term}`}
                            >
                                <text x={pad} y={14} fill="var(--color-ink-faint)" fontSize={10}>
                                    {`${cube.expiries[expiry] ?? ''} × ${term}`}
                                </text>
                                <text
                                    x={width - pad}
                                    y={14}
                                    textAnchor="end"
                                    fill="var(--color-ink-faint)"
                                    fontSize={10}
                                >
                                    {t('marketdata.irSurfaces.slopeOf', {
                                        value: slopeOf(values, cube.levels),
                                    })}
                                </text>
                                <line
                                    x1={xs[level]}
                                    y1={20}
                                    x2={xs[level]}
                                    y2={height - 16}
                                    stroke="var(--color-line)"
                                    strokeDasharray="3 4"
                                />
                                <path
                                    d={path}
                                    fill="none"
                                    stroke="var(--color-accent)"
                                    strokeWidth={2}
                                />
                                {points.map(([x, y], index) => (
                                    <circle
                                        key={`${term}-${x}`}
                                        cx={x}
                                        cy={y}
                                        r={index === level ? 5 : 3}
                                        fill={
                                            index === level
                                                ? 'var(--color-ink)'
                                                : 'var(--color-accent)'
                                        }
                                    />
                                ))}
                                {cube.levels.map((label, index) => (
                                    <text
                                        key={label}
                                        x={xs[index]}
                                        y={height - 8}
                                        textAnchor="middle"
                                        fontSize={9}
                                        className={
                                            index === level
                                                ? 'var(--color-ink-muted)'
                                                : 'var(--color-ink-faint)'
                                        }
                                    >
                                        {label}
                                    </text>
                                ))}
                            </svg>
                        </div>
                    );
                })}
            </div>
        </div>
    );
}

const PICTURE_WIDTH = 1000;
const PICTURE_HEIGHT = 560;

/** One strike level as a plane a reader turns. */
export function SurfaceReading({
    cube,
    level,
    lead,
    label,
}: {
    readonly cube: IrCube;
    readonly level: number;
    /** What the picture shows, when it is not an interest rate surface's level. */
    readonly lead?: string;
    readonly label?: string;
}): ReactNode {
    const { t } = useTranslation();
    const turning = useTurning();
    const screen = fitter(turning.view, PICTURE_WIDTH, PICTURE_HEIGHT);
    const mesh = meshOf(cube, level, screen, turning.view);
    const edges = boxOf(screen, turning.view);
    const ticks = ticksOf(cube, screen);
    return (
        <div className="space-y-3">
            <p className="text-sm text-ink-muted">
                {lead ?? t('marketdata.irSurfaces.surfaceLead')}
            </p>
            <div
                {...turning.handlers}
                tabIndex={0}
                role="application"
                aria-label={label ?? t('marketdata.irSurfaces.readings.surface')}
                className="cursor-grab touch-none rounded-md border border-line-subtle bg-surface p-2 focus-visible:outline focus-visible:outline-accent"
            >
                <svg
                    viewBox={`0 0 ${PICTURE_WIDTH} ${PICTURE_HEIGHT}`}
                    className="w-full"
                    role="img"
                    aria-label={
                        label ??
                        `${t('marketdata.irSurfaces.readings.surface')}, level ${cube.levels[level] ?? ''}`
                    }
                >
                    {edges.map((edge, index) => (
                        <line
                            key={index}
                            x1={edge.from[0]}
                            y1={edge.from[1]}
                            x2={edge.to[0]}
                            y2={edge.to[1]}
                            stroke="var(--color-line)"
                            strokeDasharray={edge.hidden ? '3 4' : undefined}
                        />
                    ))}
                    {mesh.quads.map((quad, index) => (
                        <polygon
                            key={index}
                            points={quad.points
                                .map(([x, y]) => `${x.toFixed(1)},${y.toFixed(1)}`)
                                .join(' ')}
                            fill={colourOf(shareOf(cube, quad.value))}
                            fillOpacity={0.92}
                            stroke="var(--color-surface-base)"
                        />
                    ))}
                    {mesh.wires.map((wire, index) => (
                        <polyline
                            key={index}
                            points={wire
                                .map(([x, y]) => `${x.toFixed(1)},${y.toFixed(1)}`)
                                .join(' ')}
                            fill="none"
                            stroke="var(--color-ink)"
                            strokeOpacity={0.3}
                        />
                    ))}
                    {ticks.map((tick) => (
                        <text
                            key={`${tick.label}-${tick.at[0]}`}
                            x={tick.at[0]}
                            y={tick.at[1]}
                            textAnchor="middle"
                            fontSize={10}
                            fill="var(--color-ink-faint)"
                            fontFamily="ui-monospace, Menlo, monospace"
                        >
                            {tick.label}
                        </text>
                    ))}
                </svg>
            </div>
            <p className="text-xs text-ink-faint">{t('marketdata.irSurfaces.turn')}</p>
        </div>
    );
}

/** Every level at once, stacked along the level axis. */
export function CubeReading({
    cube,
    level,
}: {
    readonly cube: IrCube;
    readonly level: number;
}): ReactNode {
    const { t } = useTranslation();
    const turning = useTurning();
    const spacing = 46;
    const half = (cube.levels.length - 1) / 2;
    const base = fitter(turning.view, PICTURE_WIDTH, PICTURE_HEIGHT, { shrink: 0.58 });
    const stacked =
        (index: number) =>
        (x: number, y: number, z: number): readonly [number, number] => {
            const [sx, sy] = base(x, y, z);
            return [sx, sy + (half - index) * spacing];
        };
    /* A sheet floats at its own volatility, so its label is placed where the sheet
       is drawn and not on the floor of the box beneath it. */
    const meanOf = (index: number): number => {
        const values = cube.expiries
            .flatMap((_, expiry) => cube.terms.map((__, term) => cube.at(expiry, term, index)))
            .filter((value): value is number => value !== undefined);
        if (values.length === 0) return cube.min;
        return values.reduce((sum, value) => sum + value, 0) / values.length;
    };
    const spine = (index: number) => stacked(index)(0, 1, liftOf(cube, meanOf(index)));
    return (
        <div className="space-y-3">
            <p className="text-sm text-ink-muted">{t('marketdata.irSurfaces.cubeLead')}</p>
            <div
                {...turning.handlers}
                tabIndex={0}
                role="application"
                aria-label={t('marketdata.irSurfaces.readings.cube')}
                className="cursor-grab touch-none rounded-md border border-line-subtle bg-surface p-2 focus-visible:outline focus-visible:outline-accent"
            >
                <svg
                    viewBox={`0 0 ${PICTURE_WIDTH} ${PICTURE_HEIGHT}`}
                    className="w-full"
                    role="img"
                    aria-label={t('marketdata.irSurfaces.readings.cube')}
                >
                    <line
                        x1={spine(0)[0]}
                        y1={spine(0)[1]}
                        x2={spine(cube.levels.length - 1)[0]}
                        y2={spine(cube.levels.length - 1)[1]}
                        stroke="var(--color-line)"
                    />
                    {cube.levels.map((label, index) => {
                        const mesh = meshOf(cube, index, stacked(index), turning.view);
                        const on = index === level;
                        return (
                            <g key={label}>
                                {mesh.quads.map((quad, q) => (
                                    <polygon
                                        key={q}
                                        points={quad.points
                                            .map(([x, y]) => `${x.toFixed(1)},${y.toFixed(1)}`)
                                            .join(' ')}
                                        fill={on ? 'var(--color-accent)' : 'var(--color-ink)'}
                                        fillOpacity={on ? 0.26 : 0.08}
                                    />
                                ))}
                                {mesh.wires.map((wire, w) => (
                                    <polyline
                                        key={w}
                                        points={wire
                                            .map(([x, y]) => `${x.toFixed(1)},${y.toFixed(1)}`)
                                            .join(' ')}
                                        fill="none"
                                        stroke={on ? 'var(--color-ink)' : 'var(--color-accent)'}
                                        strokeOpacity={on ? 0.55 : 0.24}
                                    />
                                ))}
                                <text
                                    x={spine(index)[0] - 10}
                                    y={spine(index)[1] + 4}
                                    textAnchor="end"
                                    fontSize={11}
                                    fill={on ? 'var(--color-ink)' : 'var(--color-ink-faint)'}
                                >
                                    {label}
                                </text>
                            </g>
                        );
                    })}
                </svg>
            </div>
            <p className="text-xs text-ink-faint">{t('marketdata.irSurfaces.turn')}</p>
        </div>
    );
}
