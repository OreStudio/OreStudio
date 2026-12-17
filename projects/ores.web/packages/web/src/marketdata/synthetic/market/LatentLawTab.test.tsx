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
import type { LatentLaw, LatentObject } from '../../../api/client.js';
import { TranslationProvider } from '../../../i18n/Provider.js';
import { LawTab } from './LatentLawTab.js';

const LAW: LatentLaw = {
    underlying: 'synthetic.latent.fx.fx_spot.audusd',
    factors: [
        {
            variance: 0.0144,
            longRunVariance: 0.0064,
            reversion: 4,
            volatilityOfVariance: 0.8,
            correlation: -0.5,
        },
    ],
    factorCorrelation: 0,
    skewness: -0.25,
    excessKurtosis: 3,
    expiries: [
        {
            expiryId: '1M',
            years: 0.25,
            atmVolatility: 0.1,
            skew: -0.2,
            curvature: 0.5,
            expansionSkew: -0.15,
            expansionCurvature: 0.3,
            skewness: -0.1,
            excessKurtosis: 1,
            matched: { theta: 0.0025, rho: -0.4, psi: 0.08 },
            held: { theta: 0.0025, rho: -0.4, psi: 0.05 },
            heldBy: ['butterfly'],
            quoted: { theta: 0.0036, rho: -0.3, psi: 0.05 },
        },
        {
            expiryId: '3M',
            years: 0.5,
            atmVolatility: 0.11,
            skew: -0.1,
            curvature: 0.3,
            expansionSkew: -0.1,
            expansionCurvature: 0.2,
            skewness: -0.1,
            excessKurtosis: 1,
            matched: { theta: 0.006, rho: -0.3, psi: 0.06 },
            held: { theta: 0.006, rho: -0.3, psi: 0.06 },
            heldBy: [],
            quoted: { theta: 0.006, rho: -0.3, psi: 0.06 },
        },
    ],
    settings: [
        {
            name: 'days_per_year',
            value: 252,
            setIn: 'latent_surface_start.hpp',
            bound: '',
            acted: false,
        },
        {
            name: 'butterfly_margin',
            value: 0.99,
            setIn: 'latent_surface_start.hpp',
            bound: 'butterfly',
            acted: true,
        },
        {
            name: 'rho_bound',
            value: 0.99,
            setIn: 'latent_surface_start.hpp',
            bound: 'rho_bound',
            acted: false,
        },
    ],
};

function render(law: LatentLaw | undefined, kind = 'fx_vol_surface'): string {
    const object: LatentObject = {
        name: 'synthetic.latent.fx.fx_vol_surface.audusd',
        kind,
        state: 'running',
        health: 'green',
        reason: '',
        observedAt: '2026-12-09T10:00:00Z',
        watchedSince: '2026-12-09T09:00:00Z',
        values: [],
        views: [],
        checks: [],
        changes: [],
        ...(law !== undefined && { law }),
    };
    return renderToStaticMarkup(
        <TranslationProvider>
            <LawTab object={object} />
        </TranslationProvider>,
    );
}

describe('the law tab of a latent surface', () => {
    it('shows every factor, every expiry and every setting the law reads', () => {
        const html = render(LAW);
        expect(html).toContain('data-law-factor="0"');
        expect(html).toContain('data-law-expiry="1M"');
        expect(html).toContain('data-law-expiry="3M"');
        for (const setting of LAW.settings)
            expect(html).toContain(`data-law-setting="${setting.name}"`);
        expect(html).toContain('Fixed in code');
    });

    it('marks the expiry a bound held, names the bound and states the curvature given up', () => {
        const html = render(LAW);
        expect(html.match(/data-law-held/g)).toHaveLength(1);
        expect(html).toContain('Butterfly bound');
        expect(html).toContain('Curvature given up: ψ 0.0300');
    });

    it('states which settings acted and which did not', () => {
        const html = render(LAW);
        const row = (name: string): string =>
            html.slice(html.indexOf(`data-law-setting="${name}"`)).split('</tr>')[0] ?? '';
        expect(row('butterfly_margin')).toContain('Acted');
        expect(row('rho_bound')).toContain('Did not act');
        expect(row('days_per_year')).toContain('No bound');
    });

    it('states the half-life of a factor in trading days', () => {
        expect(render(LAW)).toContain('43.7 days');
    });

    it('states the equations of the law the surface follows', () => {
        const fx = render(LAW);
        expect(fx).toContain('data-law-equation="forecast"');
        expect(fx).not.toContain('data-law-equation="projection"');

        const swaption = render(LAW, 'swaption_vol_surface');
        expect(swaption).toContain('data-law-equation="projection"');
        expect(swaption).toContain('data-law-equation="normalSmile"');
        expect(swaption).toContain('data-law-equation="butterfly"');
        expect(swaption).not.toContain('data-law-equation="forecast"');
        expect(swaption).not.toContain('data-law-equation="bounds"');
        expect(swaption).not.toContain('data-law-equation="capletMap"');

        const cap = render(LAW, 'cap_floor_vol_surface');
        expect(cap).toContain('data-law-equation="projection"');
        expect(cap).toContain('data-law-equation="capletMap"');
        expect(cap).toContain('data-law-equation="flatCap"');
        expect(cap).toContain('data-law-equation="butterfly"');
        expect(cap).not.toContain('data-law-equation="forecast"');
    });

    it('says a surface that follows no law yet has none to show', () => {
        expect(render(undefined)).toContain('follows no law yet');
    });
});
