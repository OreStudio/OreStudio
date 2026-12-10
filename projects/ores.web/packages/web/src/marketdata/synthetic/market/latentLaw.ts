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

import type { LatentLaw } from '../../../api/client.js';

/** The trading days of a year, by which a reversion a year is a half-life in days. */
export const TRADING_DAYS = 252;

type Expiry = LatentLaw['expiries'][number];
type Slice = Expiry['held'];

/** The days a deviation of a factor takes to halve, or undefined when it does not revert. */
export function halfLifeDays(reversion: number): number | undefined {
    return reversion > 0 ? (Math.LN2 / reversion) * TRADING_DAYS : undefined;
}

/** The ATM volatility of a slice at its expiry. */
export function atmOf(slice: Slice, years: number): number {
    return years > 0 && slice.theta > 0 ? Math.sqrt(slice.theta / years) : 0;
}

/** The independent part of an expiry's skew and curvature: the smile less the expansion's part. */
export function independentPart(expiry: Expiry): { skew: number; curvature: number } {
    return {
        skew: expiry.skew - expiry.expansionSkew,
        curvature: expiry.curvature - expiry.expansionCurvature,
    };
}

/** How far the quoted ATM volatility is from the law's target, in volatility. */
export function quotedGap(expiry: Expiry): number {
    return atmOf(expiry.quoted, expiry.years) - atmOf(expiry.held, expiry.years);
}

/** The curvature, in psi, the bounds took from the slice matched to the smile. */
export function curvatureGivenUp(expiry: Expiry): number {
    return Math.max(0, expiry.matched.psi - expiry.held.psi);
}

/** The bounds that shaped any expiry, so a reader sees which settings acted without a search. */
export function boundsThatActed(law: LatentLaw): ReadonlySet<string> {
    return new Set(law.expiries.flatMap((expiry) => expiry.heldBy));
}
