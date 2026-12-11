/* -*- mode: typescript; tab-width: 4; indent-tabs-mode: nil -*-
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
 * FOR A PARTICULAR PURPOSE. See the GNU General Public License for more details.
 *
 * You should have received a copy of the GNU General Public License along with
 * this program; if not, write to the Free Software Foundation, Inc., 51 Franklin
 * Street, Fifth Floor, Boston, MA 02110-1301, USA.
 *
 */

import type { ReactNode } from 'react';
import { renderToStaticMarkup } from 'react-dom/server';
import { MemoryRouter } from 'react-router';
import { describe, expect, it } from 'vitest';
import type { LatentMarket, LatentObject } from '../../../api/client.js';
import { TranslationProvider } from '../../../i18n/Provider.js';
import { LatentHealth, deliveringViews, latentCounts, latentRows } from './LatentHealthView.js';
import { ProfilesCard } from './LatentObjectPage.js';

/** A swaption vendor's profile: half a basis point of normal volatility at the money. */
const SWAPTION_PROFILE = {
    noise: 0.00005,
    wingWidening: 1,
    expiryWidening: 0,
    quoteStep: 0.00001,
    missingProbability: 0.02,
    staleProbability: 0.05,
    outlierProbability: 0.001,
    outlierSize: 0.0005,
    bias: 0,
};

function latent(over: Partial<LatentObject>): LatentObject {
    return {
        name: 'synthetic.fx.eurusd',
        kind: 'fx_spot',
        state: 'running',
        health: 'green',
        reason: '',
        observedAt: '2026-12-08T19:00:00Z',
        values: [{ label: 'spot', value: 1.16 }],
        views: [],
        watchedSince: '2026-12-08T17:00:00Z',
        checks: [
            { code: 'inputs', grade: 'green', reason: '', where: [] },
            { code: 'range', grade: 'green', reason: '', where: [] },
            { code: 'motion', grade: 'green', reason: '', where: [] },
        ],
        changes: [],
        ...over,
    };
}

const SURFACE = latent({
    name: 'synthetic.latent.fx.usdzar',
    kind: 'fx_vol_surface',
    health: 'red',
    values: [],
    views: [
        {
            name: 'a',
            expected: 65,
            delivered: 65,
            stale: 0,
            distance: 0,
            allowed: 0,
            profile: SWAPTION_PROFILE,
        },
        {
            name: 'b',
            expected: 65,
            delivered: 0,
            stale: 0,
            distance: 0,
            allowed: 0.02,
            profile: SWAPTION_PROFILE,
        },
    ],
    checks: [
        { code: 'inputs', grade: 'red', reason: 'It produced nothing: curve:zaronia', where: [] },
        { code: 'views', grade: 'red', reason: 'No point from b', where: ['b'] },
        { code: 'range', grade: 'green', reason: '', where: [] },
    ],
});

const CURVE = latent({
    name: 'synthetic.ir.sofr',
    kind: 'ir_curve',
    health: 'amber',
    values: [
        { label: '1M', value: 0.036 },
        { label: '10Y', value: 0.041 },
    ],
    checks: [
        {
            code: 'motion',
            grade: 'amber',
            reason: 'It did not move over its last 5 samples',
            where: [],
        },
    ],
});

const MARKET: LatentMarket = {
    asOf: '2026-12-08T19:00:05Z',
    objects: [latent({}), latent({ name: 'synthetic.fx.audusd' }), CURVE, SURFACE],
};

function render(node: ReactNode, search = ''): string {
    return renderToStaticMarkup(
        <TranslationProvider>
            <MemoryRouter initialEntries={[`/${search}`]}>{node}</MemoryRouter>
        </TranslationProvider>,
    );
}

function rowsOf(html: string): number {
    return html.split('data-latent-health=').length - 1;
}

describe('the health of the latent market', () => {
    it('counts the objects of each grade', () => {
        expect(latentCounts(MARKET.objects)).toEqual({ green: 2, amber: 1, red: 1, none: 0 });
    });

    it('lists the worst first, and then by kind and by name', () => {
        expect(latentRows(MARKET.objects).map((object) => object.name)).toEqual([
            'synthetic.latent.fx.usdzar',
            'synthetic.ir.sofr',
            'synthetic.fx.audusd',
            'synthetic.fx.eurusd',
        ]);
    });

    it('counts the views that stated a point', () => {
        expect(deliveringViews(SURFACE)).toBe(1);
    });

    it('draws a ring for the whole market and one for each kind', () => {
        const html = render(<LatentHealth market={MARKET} />);
        expect(html).toContain(
            'aria-label="All latent objects: 2 green, 1 amber, 1 red, 0 with no health"',
        );
        expect(html).toContain(
            'aria-label="Spot feeds: 2 green, 0 amber, 0 red, 0 with no health"',
        );
        expect(html).toContain(
            'aria-label="Latent FX surfaces: 0 green, 0 amber, 1 red, 0 with no health"',
        );
        expect(html).toContain(
            'aria-label="Derived FX volatility: 0 green, 0 amber, 0 red, 0 with no health"',
        );
    });

    it('states each failing check of an object with its reason, and its views', () => {
        const html = render(<LatentHealth market={MARKET} />);
        expect(html).toContain('It produced nothing: curve:zaronia');
        expect(html).toContain('No point from b');
        expect(html).toContain('It did not move over its last 5 samples');
        expect(html).toContain('1 of 2');
        expect(html).toContain('Every check is green.');
        const first = html.indexOf('data-latent-health="red"');
        const second = html.indexOf('data-latent-health="amber"');
        const third = html.indexOf('data-latent-health="green"');
        expect(first).toBeGreaterThan(-1);
        expect(first).toBeLessThan(second);
        expect(second).toBeLessThan(third);
    });

    it('draws the shape of many values, the number of one and a word for none', () => {
        const html = render(<LatentHealth market={MARKET} />);
        expect(html).toContain('aria-label="Values of synthetic.ir.sofr now"');
        expect(html).toContain('1.16000');
        expect(html).toContain('No value');
    });

    it('draws a surface that states its smiles as one small line for each expiry', () => {
        const smiles = latent({
            name: 'synthetic.latent.fx.fx_vol_surface.audusd',
            kind: 'fx_vol_surface',
            values: [
                { label: '1M 25P', value: 0.11 },
                { label: '1M ATM', value: 0.1 },
                { label: '1M 25C', value: 0.105 },
                { label: '3M 25P', value: 0.115 },
                { label: '3M ATM', value: 0.104 },
                { label: '3M 25C', value: 0.108 },
            ],
        });
        const html = render(<LatentHealth market={{ ...MARKET, objects: [smiles] }} />);
        const plot = html.slice(
            html.indexOf('aria-label="Values of synthetic.latent.fx.fx_vol_surface.audusd now"'),
        );
        expect(plot.slice(0, plot.indexOf('</svg>')).match(/<path /g)?.length).toBe(2);
    });

    it('lists an object of a kind this build does not know under its code', () => {
        const html = render(
            <LatentHealth
                market={{ asOf: '', objects: [latent({ name: 'x', kind: 'equity_spot' })] }}
            />,
        );
        expect(html).toContain('equity_spot');
        expect(html).toContain(
            'aria-label="All latent objects: 1 green, 0 amber, 0 red, 0 with no health"',
        );
    });

    it('links each object to its page', () => {
        const html = render(<LatentHealth market={MARKET} />);
        expect(html).toContain('href="/market-data/synthetic/latent/synthetic.ir.sofr"');
    });

    it('lists an object with no sample after the red ones, with the reason of its node', () => {
        const stopped = latent({
            name: 'synthetic.latent.fx.audusd',
            kind: 'fx_vol_surface',
            state: 'stopped',
            health: 'none',
            reason: 'Stopped by super_admin: a test.',
            values: [],
            checks: [],
        });
        const market = { asOf: MARKET.asOf, objects: [...MARKET.objects, stopped] };
        expect(latentRows(market.objects).map((one) => one.health)).toEqual([
            'red',
            'none',
            'amber',
            'green',
            'green',
        ]);
        expect(latentCounts(market.objects).none).toBe(1);
        const html = render(<LatentHealth market={market} />);
        expect(html).toContain('Stopped by super_admin: a test.');
        expect(html).toContain('href="/market-data/synthetic/latent/synthetic.latent.fx.audusd"');
        expect(html).toContain('1 with no health');
    });

    it('says so when no object has stated a sample', () => {
        const html = render(<LatentHealth market={{ asOf: '', objects: [] }} />);
        expect(html).toContain('No latent object has stated a sample yet.');
    });
});

describe('the filters and the pages of the latent objects', () => {
    it('keeps only the objects of the asset class the address names', () => {
        const html = render(<LatentHealth market={MARKET} />, '?class=interest_rates');
        expect(rowsOf(html)).toBe(1);
        expect(html).toContain('synthetic.ir.sofr');
        expect(html).not.toContain('synthetic.fx.eurusd');
    });

    it('finds an object by a part of its name, in any case', () => {
        const html = render(<LatentHealth market={MARKET} />, '?name=AUD');
        expect(rowsOf(html)).toBe(1);
        expect(html).toContain('synthetic.fx.audusd');
    });

    it('narrows by kind and by grade together', () => {
        expect(rowsOf(render(<LatentHealth market={MARKET} />, '?kind=fx_spot&grade=green'))).toBe(
            2,
        );
        expect(rowsOf(render(<LatentHealth market={MARKET} />, '?kind=fx_spot&grade=red'))).toBe(0);
    });

    it('says so when no object matches, and still draws the rings of the whole market', () => {
        const html = render(<LatentHealth market={MARKET} />, '?name=nothing');
        expect(html).toContain('Nothing matches these filters.');
        expect(html).toContain('All latent objects: 2 green, 1 amber, 1 red, 0 with no health');
    });

    it('shows a page of the objects at a time once there are more than a page', () => {
        const many: LatentMarket = {
            asOf: MARKET.asOf,
            objects: Array.from({ length: 20 }, (_, i) =>
                latent({ name: `synthetic.fx.pair${String(i).padStart(2, '0')}` }),
            ),
        };
        const html = render(<LatentHealth market={many} />);
        expect(rowsOf(html)).toBe(15);
        expect(html).toContain('1–15 of 20');
    });

    it('draws a choice of one option only when the address sets it, so it can be cleared', () => {
        const spots: LatentMarket = {
            asOf: MARKET.asOf,
            objects: MARKET.objects.filter((object) => object.kind === 'fx_spot'),
        };
        expect(render(<LatentHealth market={spots} />)).not.toContain('aria-label="Kind"');
        expect(render(<LatentHealth market={spots} />, '?kind=fx_spot')).toContain(
            'aria-label="Kind"',
        );
    });

    it('draws no pager for a list that fits on a page', () => {
        expect(render(<LatentHealth market={MARKET} />)).not.toContain('1–4 of 4');
    });

    it("states each view's noise profile in basis points beside its name", () => {
        const html = render(
            <ProfilesCard views={SURFACE.views} names={new Map([['a', 'bloomberg swaption']])} />,
        );
        expect(html).toContain('bloomberg swaption');
        expect(html).toContain('aria-label="Noise profiles of the vendor views"');
        expect(html).toContain('>0.50<');
        expect(html).toContain('>0.10<');
        expect(html).toContain('0.1% of 5.00 bp');
        expect(html).toContain('>5.0%<');
    });
});
