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
import type { LatentLaw } from '../../../api/client.js';
import {
    atmOf,
    boundsThatActed,
    curvatureGivenUp,
    halfLifeDays,
    independentPart,
    quotedGap,
} from './latentLaw.js';

const expiry: LatentLaw['expiries'][number] = {
    expiryId: '1M',
    years: 0.25,
    atmVolatility: 0.1,
    skew: -0.2,
    curvature: 0.5,
    expansionSkew: -0.15,
    expansionCurvature: 0.3,
    skewness: -0.1,
    excessKurtosis: 1.0,
    matched: { theta: 0.0025, rho: -0.4, psi: 0.08 },
    held: { theta: 0.0025, rho: -0.4, psi: 0.05 },
    heldBy: ['butterfly'],
    quoted: { theta: 0.0036, rho: -0.3, psi: 0.05 },
};

describe('the numbers a reader of a surface law sees', () => {
    it('states a reversion as the trading days a deviation takes to halve', () => {
        expect(halfLifeDays(Math.LN2)).toBeCloseTo(252);
        expect(halfLifeDays(0)).toBeUndefined();
    });

    it('splits the smile into the expansion and the independent part', () => {
        const part = independentPart(expiry);
        expect(part.skew).toBeCloseTo(-0.05);
        expect(part.curvature).toBeCloseTo(0.2);
    });

    it('measures the quote against the target in volatility', () => {
        expect(atmOf(expiry.held, expiry.years)).toBeCloseTo(0.1);
        expect(quotedGap(expiry)).toBeCloseTo(0.02);
    });

    it('states the curvature a bound took, and none when it took none', () => {
        expect(curvatureGivenUp(expiry)).toBeCloseTo(0.03);
        expect(curvatureGivenUp({ ...expiry, held: expiry.matched })).toBe(0);
    });

    it('names every bound that acted on some expiry', () => {
        const law: LatentLaw = {
            underlying: 'spot',
            factors: [],
            factorCorrelation: 0,
            skewness: 0,
            excessKurtosis: 0,
            expiries: [expiry, { ...expiry, heldBy: ['calendar', 'butterfly'] }],
            settings: [],
        };
        expect([...boundsThatActed(law)].sort()).toEqual(['butterfly', 'calendar']);
    });
});
