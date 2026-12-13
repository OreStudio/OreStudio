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
import type { LatentObject } from '../../../api/client.js';
import { useTranslation } from '../../../i18n/Provider.js';
import { cubeOfGrid, type IrCube } from '../../irSurfacePlot.js';
import { SmileChart, expiryColour, smilePaths } from '../../SmileChart.js';

/**
 * The shape of a latent object, drawn.
 *
 * A value names its place on the object by its label. A surface labels a value by
 * its first part and the rest, such as "1M 25P" for an FX surface or "10Y 1M ATM"
 * for a swaption surface, so its values make a grid of one line for each first
 * part; any other object labels a value by its pillar, so its values make one
 * line. A cap and floor surface labels its ATM value by its maturity, such as
 * "5Y ATM", so its values make one line across maturities. An object with one
 * value, a spot, has no shape.
 */

const FIELD = 'marketdata.health.latent.object';

const SURFACE_KINDS: ReadonlySet<string> = new Set(['fx_vol_surface', 'swaption_vol_surface']);
/** The kinds whose volatilities are normal, as a rates surface states them. */
const NORMAL_KINDS: ReadonlySet<string> = new Set([
    'swaption_vol_surface',
    'cap_floor_vol_surface',
]);
const VOL_KINDS: ReadonlySet<string> = new Set([
    ...SURFACE_KINDS,
    ...NORMAL_KINDS,
    'derived_fx_vol',
    'derived_ir_vol',
]);

/** The values of an object as a grid, in the order the object states them. */
export function latentCubeOf(values: LatentObject['values'], kind: string): IrCube | undefined {
    const gridded = SURFACE_KINDS.has(kind);
    const rows: string[] = [];
    const columns: string[] = [];
    const cells = new Map<string, number>();
    for (const value of values) {
        const cut = gridded ? value.label.indexOf(' ') : -1;
        const row = cut < 0 ? '' : value.label.slice(0, cut);
        const column = cut < 0 ? value.label : value.label.slice(cut + 1);
        if (!rows.includes(row)) rows.push(row);
        if (!columns.includes(column)) columns.push(column);
        cells.set(`${row}|${column}`, value.value);
    }
    if (columns.length < 2) return undefined;
    return cubeOfGrid(
        rows,
        columns,
        rows.map((row) => columns.map((column) => cells.get(`${row}|${column}`))),
    );
}

/**
 * How a value of the object reads on an axis: a normal volatility, as a swaption
 * or a cap and floor surface states it, in basis points; any other volatility as
 * a percentage.
 */
export function latentFormat(kind: string): (value: number) => string {
    if (NORMAL_KINDS.has(kind)) return (value) => `${(value * 10000).toFixed(1)} bp`;
    return VOL_KINDS.has(kind)
        ? (value) => `${(value * 100).toFixed(1)}%`
        : (value) => value.toFixed(4);
}

/** The full picture of an object's shape, or nothing when it has none. */
export function LatentShapePlot({ object }: { readonly object: LatentObject }): ReactNode {
    const { t } = useTranslation();
    const cube = latentCubeOf(object.values, object.kind);
    if (cube === undefined) return null;
    return (
        <div className="space-y-2" data-latent-plot={object.name}>
            <p className="text-sm text-ink-muted">
                {t(cube.expiries.length > 1 ? `${FIELD}.plotSurface` : `${FIELD}.plotLine`)}
            </p>
            <SmileChart
                sets={[{ cube }]}
                label={t('marketdata.health.latent.plotOf', { name: object.name })}
                format={latentFormat(object.kind)}
            />
        </div>
    );
}

const MINI_WIDTH = 120;
const MINI_HEIGHT = 46;

/** The shape of an object at the size of a row of a list, one line for each expiry. */
export function LatentMiniPlot({
    cube,
    label,
}: {
    readonly cube: IrCube;
    readonly label: string;
}): ReactNode {
    const frame = { x0: 6, x1: MINI_WIDTH - 6, y0: 5, y1: MINI_HEIGHT - 5 };
    const paths = smilePaths(cube, frame, cube.min, cube.max);
    return (
        <svg
            viewBox={`0 0 ${MINI_WIDTH} ${MINI_HEIGHT}`}
            className="h-10 w-28"
            role="img"
            aria-label={label}
        >
            {paths.map((path, row) =>
                path === '' ? null : (
                    <path
                        key={row}
                        d={path}
                        fill="none"
                        stroke={expiryColour(row, cube.expiries.length)}
                        strokeWidth={1}
                    />
                ),
            )}
        </svg>
    );
}
