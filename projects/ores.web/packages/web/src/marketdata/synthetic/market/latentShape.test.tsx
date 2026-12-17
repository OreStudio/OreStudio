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

import { renderToStaticMarkup } from 'react-dom/server';
import { describe, expect, it } from 'vitest';
import type { LatentObject } from '../../../api/client.js';
import { TranslationProvider } from '../../../i18n/Provider.js';
import { LatentShapePlot, latentCubeOf, latentFormat } from './latentShape.js';

/**
 * The shape of a latent object is read from the labels of its values: a surface
 * labels each value by its expiry and its strike, a curve by its pillar alone,
 * and a spot states one value, which has no shape.
 */

const SMILES: LatentObject['values'] = [
    { label: '1M 25P', value: 0.11 },
    { label: '1M ATM', value: 0.1 },
    { label: '1M 25C', value: 0.105 },
    { label: '3M 25P', value: 0.115 },
    { label: '3M ATM', value: 0.104 },
];

function surface(values: LatentObject['values']): LatentObject {
    return {
        name: 'synthetic.latent.fx.fx_vol_surface.audusd',
        kind: 'fx_vol_surface',
        state: 'running',
        health: 'green',
        reason: '',
        observedAt: '2026-12-09T10:00:00Z',
        watchedSince: '2026-12-09T09:00:00Z',
        values,
        views: [],
        checks: [],
        changes: [],
    };
}

describe('the shape of a latent object', () => {
    it('reads a surface as one row for each expiry and one column for each strike', () => {
        const cube = latentCubeOf(SMILES, 'fx_vol_surface');

        expect(cube?.expiries).toEqual(['1M', '3M']);
        expect(cube?.terms).toEqual(['25P', 'ATM', '25C']);
        expect(cube?.at(1, 1, 0)).toBe(0.104);
        expect(cube?.at(1, 2, 0)).toBeUndefined();
    });

    it('reads a swaption surface as one row for each swap tenor and one column for each expiry', () => {
        const cube = latentCubeOf(
            [
                { label: '2Y 1M ATM', value: 0.0081 },
                { label: '2Y 1Y ATM', value: 0.0085 },
                { label: '10Y 1M ATM', value: 0.0072 },
                { label: '10Y 1Y ATM', value: 0.0076 },
            ],
            'swaption_vol_surface',
        );

        // The grid's first axis holds a label's first part and its second the rest, so for a
        // swaption surface the cube's expiries axis holds the swap tenors.
        expect(cube?.expiries).toEqual(['2Y', '10Y']);
        expect(cube?.terms).toEqual(['1M ATM', '1Y ATM']);
        expect(cube?.at(1, 1, 0)).toBe(0.0076);
        expect(latentFormat('swaption_vol_surface')(0.0085)).toBe('85.0 bp');
    });

    it('reads a cap and floor surface as one line of its ATM caps, in basis points', () => {
        const cube = latentCubeOf(
            [
                { label: '1Y ATM', value: 0.0079 },
                { label: '5Y ATM', value: 0.0091 },
                { label: '10Y ATM', value: 0.0088 },
            ],
            'cap_floor_vol_surface',
        );

        expect(cube?.expiries).toEqual(['']);
        expect(cube?.terms).toEqual(['1Y ATM', '5Y ATM', '10Y ATM']);
        expect(cube?.at(0, 1, 0)).toBe(0.0091);
        expect(latentFormat('cap_floor_vol_surface')(0.0091)).toBe('91.0 bp');
    });

    it('reads a curve as one line of its pillars, in the order it states them', () => {
        const cube = latentCubeOf(
            [
                { label: 'ON Rate', value: 0.031 },
                { label: '1M', value: 0.036 },
                { label: '10Y', value: 0.041 },
            ],
            'ir_curve',
        );

        expect(cube?.expiries).toEqual(['']);
        expect(cube?.terms).toEqual(['ON Rate', '1M', '10Y']);
    });

    it('reads a volatility as a percentage and any other value as a level', () => {
        expect(latentFormat('derived_ir_vol')(0.0712)).toBe('7.1%');
        expect(latentFormat('ir_curve')(0.0712)).toBe('0.0712');
    });

    it('reads no shape from a spot', () => {
        expect(latentCubeOf([{ label: 'spot', value: 1.16 }], 'fx_spot')).toBeUndefined();
        expect(latentCubeOf([], 'fx_vol_surface')).toBeUndefined();
    });

    it('draws a surface as one smile for each expiry', () => {
        const html = renderToStaticMarkup(
            <TranslationProvider>
                <LatentShapePlot object={surface(SMILES)} />
            </TranslationProvider>,
        );

        expect(html).toContain('data-smile="1M"');
        expect(html).toContain('data-smile="3M"');
        expect(html).toContain('One line for each expiry');
    });
});
