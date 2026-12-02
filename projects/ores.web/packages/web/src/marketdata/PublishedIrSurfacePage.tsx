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

import { useQuery } from '@tanstack/react-query';
import { useMemo, useRef, useState, type ReactNode } from 'react';
import { useParams } from 'react-router';
import { api, type PublishedIrSurfaceGrid } from '../api/client.js';
import { useTranslation } from '../i18n/Provider.js';
import { AreaTrail } from '../shell/AreaTrail.js';
import { Notice, PageHeader, Tag } from '../ui/Primitives.js';
import { formatDateTime } from '../ui/Time.js';
import {
    DEFAULT_VIEW,
    boxOf,
    colourOf,
    cubeOf,
    fitter,
    meshOf,
    shareOf,
    ticksOf,
    type IrCube,
    type View,
} from './irSurfacePlot.js';

/**
 * One published interest rate surface, read four ways.
 *
 * A swaption quotes an expiry, an underlying term and a strike level, so the
 * volatility is a fourth number and no single picture holds all four. Each reading
 * fixes one axis and answers a different question: the ladder the numbers, the skew
 * the slope, the surface the shape, the cube the level axis. All four ship, because
 * a person changes question without changing screen.
 */

const READING_KEY = {
    ladder: 'marketdata.irSurfaces.readings.ladder',
    skew: 'marketdata.irSurfaces.readings.skew',
    surface: 'marketdata.irSurfaces.readings.surface',
    cube: 'marketdata.irSurfaces.readings.cube',
} as const;

type Reading = keyof typeof READING_KEY;

const READINGS: readonly Reading[] = ['ladder', 'skew', 'surface', 'cube'];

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
}: {
    readonly cube: IrCube;
    readonly level: number;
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
    const lines = useMemo(() => {
        const all = cube.terms.flatMap((_, term) =>
            cube.levels.map((__, index) => cube.at(expiry, term, index)),
        );
        const stated = all.filter((value): value is number => value !== undefined);
        const min = stated.length === 0 ? 0 : Math.min(...stated);
        const max = stated.length === 0 ? 0 : Math.max(...stated);
        return { min, max };
    }, [cube, expiry]);
    const width = 640;
    const height = 104;
    const pad = 30;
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
                                className="w-full"
                                role="img"
                                aria-label={`${cube.expiries[expiry] ?? ''} by ${term}`}
                            >
                                <text x={pad} y={14} className="fill-ink-faint" fontSize={10}>
                                    {`${cube.expiries[expiry] ?? ''} × ${term}`}
                                </text>
                                <text
                                    x={width - pad}
                                    y={14}
                                    textAnchor="end"
                                    className="fill-ink-faint"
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
                                    className="stroke-line"
                                    strokeDasharray="3 4"
                                />
                                <path
                                    d={path}
                                    fill="none"
                                    className="stroke-accent"
                                    strokeWidth={2}
                                />
                                {points.map(([x, y], index) => (
                                    <circle
                                        key={`${term}-${x}`}
                                        cx={x}
                                        cy={y}
                                        r={index === level ? 5 : 3}
                                        className={index === level ? 'fill-ink' : 'fill-accent'}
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
                                            index === level ? 'fill-ink-muted' : 'fill-ink-faint'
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
}: {
    readonly cube: IrCube;
    readonly level: number;
}): ReactNode {
    const { t } = useTranslation();
    const turning = useTurning();
    const screen = fitter(turning.view, PICTURE_WIDTH, PICTURE_HEIGHT);
    const mesh = meshOf(cube, level, screen, turning.view);
    const edges = boxOf(screen, turning.view);
    const ticks = ticksOf(cube, screen);
    return (
        <div className="space-y-3">
            <p className="text-sm text-ink-muted">{t('marketdata.irSurfaces.surfaceLead')}</p>
            <div
                {...turning.handlers}
                tabIndex={0}
                role="application"
                aria-label={t('marketdata.irSurfaces.readings.surface')}
                className="cursor-grab touch-none rounded-md border border-line-subtle bg-surface p-2 focus-visible:outline focus-visible:outline-accent"
            >
                <svg
                    viewBox={`0 0 ${PICTURE_WIDTH} ${PICTURE_HEIGHT}`}
                    className="w-full"
                    role="img"
                    aria-label={`${t('marketdata.irSurfaces.readings.surface')}, level ${cube.levels[level] ?? ''}`}
                >
                    {edges.map((edge, index) => (
                        <line
                            key={index}
                            x1={edge.from[0]}
                            y1={edge.from[1]}
                            x2={edge.to[0]}
                            y2={edge.to[1]}
                            className="stroke-line"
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
                            className="stroke-surface"
                        />
                    ))}
                    {mesh.wires.map((wire, index) => (
                        <polyline
                            key={index}
                            points={wire
                                .map(([x, y]) => `${x.toFixed(1)},${y.toFixed(1)}`)
                                .join(' ')}
                            fill="none"
                            className="stroke-ink"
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
                            className="fill-ink-faint font-mono"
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
    const outOf = base(0, 1, 0);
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
                        x1={outOf[0]}
                        y1={outOf[1] + half * spacing}
                        x2={outOf[0]}
                        y2={outOf[1] - half * spacing}
                        className="stroke-line"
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
                                        className={on ? 'fill-accent' : 'fill-ink'}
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
                                        className={on ? 'stroke-ink' : 'stroke-accent'}
                                        strokeOpacity={on ? 0.55 : 0.24}
                                    />
                                ))}
                                <text
                                    x={outOf[0] - 10}
                                    y={outOf[1] + (half - index) * spacing + 4}
                                    textAnchor="end"
                                    fontSize={11}
                                    className={on ? 'fill-ink' : 'fill-ink-faint'}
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

export function PublishedIrSurfacePage(): ReactNode {
    const { t, language } = useTranslation();
    const { blueprintId = '', asOf = '' } = useParams();
    const surface = useQuery({
        queryKey: ['published-ir-surface', blueprintId, asOf],
        queryFn: () => api.publishedIrSurface({ blueprintId, asOf: decodeURIComponent(asOf) }),
        enabled: blueprintId !== '' && asOf !== '',
    });
    const [reading, setReading] = useState<Reading>('ladder');
    const [level, setLevel] = useState<number | undefined>(undefined);

    if (surface.isPending) {
        return <p className="text-sm text-ink-muted">{t('common.loading')}</p>;
    }
    if (surface.isError) {
        return <Notice tone="error">{surface.error.message}</Notice>;
    }
    const found: PublishedIrSurfaceGrid = surface.data;
    const cube = cubeOf(found);
    const picked =
        level === undefined
            ? Math.max(
                  0,
                  cube.levels.findIndex((label) => label === 'ATM'),
              )
            : Math.min(level, Math.max(0, cube.levels.length - 1));
    return (
        <div className="space-y-6">
            <div>
                <AreaTrail
                    area="marketdata"
                    screen={t('marketdata.irSurfaces.one')}
                    steps={[
                        {
                            label: t('marketdata.irSurfaces.title'),
                            to: '/market-data/published-ir-surfaces',
                        },
                    ]}
                />
                <PageHeader
                    title={found.blueprint_name}
                    description={t('marketdata.irSurfaces.oneLead', {
                        asOf: formatDateTime(found.as_of, language),
                        by: found.published_by,
                    })}
                />
            </div>

            <section className="card space-y-3 p-6">
                <div className="flex flex-wrap items-center gap-2">
                    <Tag tone="neutral">{found.model}</Tag>
                    {found.superseded_at !== null && (
                        <Tag tone="muted">
                            {t('marketdata.surfaces.supersededAt', {
                                at: formatDateTime(found.superseded_at, language),
                            })}
                        </Tag>
                    )}
                </div>
                <dl className="grid gap-x-6 gap-y-1 text-sm sm:grid-cols-2">
                    <div className="flex justify-between gap-3">
                        <dt className="text-ink-faint">{t('marketdata.surfaces.asOf')}</dt>
                        <dd className="font-mono">{formatDateTime(found.as_of, language)}</dd>
                    </div>
                    <div className="flex justify-between gap-3">
                        <dt className="text-ink-faint">{t('marketdata.surfaces.publishedAt')}</dt>
                        <dd className="font-mono">
                            {found.published_at === null
                                ? ''
                                : formatDateTime(found.published_at, language)}
                        </dd>
                    </div>
                </dl>
                <div className="flex flex-wrap gap-4 text-xs text-ink-faint">
                    <span>
                        {t('marketdata.irSurfaces.fitSummary', {
                            expiries: cube.expiries.length,
                            terms: cube.terms.length,
                            levels: cube.levels.length,
                        })}
                    </span>
                    <span className="font-mono">{found.series_id}</span>
                </div>
            </section>

            <section className="card space-y-4 p-6">
                <header className="flex flex-wrap items-center justify-between gap-3">
                    <h2 className="text-lg font-medium">{t('marketdata.surfaces.grid')}</h2>
                    <div className="flex flex-wrap items-center gap-2">
                        <span className="text-xs text-ink-faint">
                            {t('marketdata.irSurfaces.level')}
                        </span>
                        {cube.levels.map((label, index) => (
                            <button
                                key={label}
                                type="button"
                                aria-pressed={index === picked}
                                onClick={() => setLevel(index)}
                                className={
                                    index === picked
                                        ? 'rounded border border-accent px-2 py-1 text-sm'
                                        : 'rounded border border-line px-2 py-1 text-sm text-ink-muted hover:text-ink'
                                }
                            >
                                {label}
                            </button>
                        ))}
                        <span className="mx-2 h-4 w-px bg-line" />
                        {READINGS.map((option) => (
                            <button
                                key={option}
                                type="button"
                                aria-pressed={option === reading}
                                onClick={() => setReading(option)}
                                className={
                                    option === reading
                                        ? 'rounded border border-accent px-2 py-1 text-sm'
                                        : 'rounded border border-line px-2 py-1 text-sm text-ink-muted hover:text-ink'
                                }
                            >
                                {t(READING_KEY[option])}
                            </button>
                        ))}
                    </div>
                </header>
                {cube.expiries.length === 0 ||
                cube.terms.length === 0 ||
                cube.levels.length === 0 ? (
                    <p className="text-sm text-ink-muted">{t('marketdata.irSurfaces.noGrid')}</p>
                ) : reading === 'ladder' ? (
                    <LadderReading cube={cube} level={picked} />
                ) : reading === 'skew' ? (
                    <SkewReading cube={cube} level={picked} />
                ) : reading === 'surface' ? (
                    <SurfaceReading cube={cube} level={picked} />
                ) : (
                    <CubeReading cube={cube} level={picked} />
                )}
            </section>
        </div>
    );
}
