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

import { QueryClient, QueryClientProvider } from '@tanstack/react-query';
import { renderToStaticMarkup } from 'react-dom/server';
import { MemoryRouter, Route, Routes } from 'react-router';
import { describe, expect, it } from 'vitest';
import type { PublishedIrSurfaceGrid } from '../api/client.js';
import { TranslationProvider } from '../i18n/Provider.js';
import { CubeReading, LadderReading, SkewReading, SurfaceReading, slopeOf } from './IrReadings.js';
import { PublishedIrSurfacePage } from './PublishedIrSurfacePage.js';
import { irSurfaceStateKey } from './PublishedIrSurfacesPage.js';
import { cubeOf } from './irSurfacePlot.js';

const blueprint = '0c9f8a71-2d3e-4b6a-8f10-5e2b7c4d9a01';
const asOf = '2026-12-01T23:46:23Z';

const EXPIRIES = ['1Y', '5Y', '10Y'];
const TERMS = ['2Y', '30Y'];
const LEVELS = ['-1', 'ATM', '+1'];

/** A surface whose level rises with the expiry and the level, with no holes. */
const surface: PublishedIrSurfaceGrid = {
    blueprint_name: 'USD-SWAPTION',
    model: 'normal_essvi',
    publish_request_id: '4b7a1d20-6f3c-4c88-9a51-2d0e7f6b8c34',
    as_of: asOf,
    series_id: 'e9c02e6b-ed19-56e7-99c8-1d0193b2d30a',
    published_at: '2026-12-01T23:46:24Z',
    published_by: 'ores_bright_faraday_marketdata_service',
    superseded_at: null,
    expiries: EXPIRIES,
    terms: TERMS,
    strike_levels: LEVELS,
    points: EXPIRIES.flatMap((expiry, i) =>
        TERMS.flatMap((term, j) =>
            LEVELS.map((level, k) => ({
                expiry,
                term,
                strike_level: level,
                volatility: 0.008 + i * 0.001 + j * 0.0001 + k * 0.0002,
            })),
        ),
    ),
};

const cube = cubeOf(surface);

function draw(node: React.ReactNode): string {
    return renderToStaticMarkup(<TranslationProvider>{node}</TranslationProvider>);
}

describe('reading one interest rate surface', () => {
    it('states the ladder in basis points, an expiry a row and a term a column', () => {
        const page = draw(<LadderReading cube={cube} level={1} marks={new Map()} />);
        expect(page).not.toContain('data-mark');
        expect(page).toContain('2Y');
        expect(page).toContain('30Y');
        // The 1Y row at the money, and the 10Y row at the money.
        expect(page).toContain('82.0');
        expect(page).toContain('102.0');
    });

    it('marks the cell of the ladder a measure doubts, by its expiry and its term', () => {
        const marks = new Map([
            [
                `${EXPIRIES[0] ?? ''} x ${TERMS[0] ?? ''}`,
                [{ code: 'arbitrage', grade: 'red' as const }],
            ],
        ]);

        const page = draw(<LadderReading cube={cube} level={1} marks={marks} />);

        expect(page.match(/data-mark="red"/g) ?? []).toHaveLength(1);
    });

    it('draws one line per term for the expiry, and states its slope', () => {
        const page = draw(<SkewReading cube={cube} level={1} />);
        expect(page.match(/<svg/g) ?? []).toHaveLength(TERMS.length);
        expect(page).toContain('×');
        // Three levels, a tenth of a basis point apart per level.
        expect(page).toContain('2.0');
    });

    it('draws one strike level as a plane inside a box of twelve edges', () => {
        const page = draw(<SurfaceReading cube={cube} level={1} />);
        expect(page.match(/<polygon/g) ?? []).toHaveLength(
            (EXPIRIES.length - 1) * (TERMS.length - 1),
        );
        expect(page.match(/<line/g) ?? []).toHaveLength(12);
        expect(page).toContain('1Y');
    });

    it('draws every level at once, stacked', () => {
        const page = draw(<CubeReading cube={cube} level={1} />);
        expect(page.match(/<polygon/g) ?? []).toHaveLength(
            LEVELS.length * (EXPIRIES.length - 1) * (TERMS.length - 1),
        );
        for (const level of LEVELS) expect(page).toContain(level);
    });

    it('reads a slope in basis points per standard deviation', () => {
        expect(slopeOf([0.0078, 0.008, 0.0082], LEVELS)).toBe('2.0');
        expect(slopeOf([undefined, 0.008, 0.0082], ['-1', 'ATM', '+1'])).toBe('2.0');
        expect(slopeOf([undefined, undefined, undefined], LEVELS)).toBe('0.0');
    });
});

describe('the published interest rate surface page', () => {
    it('opens on the ladder, offering every level and every reading', () => {
        const client = new QueryClient();
        client.setQueryData(['published-ir-surface', blueprint, asOf], surface);
        const page = renderToStaticMarkup(
            <QueryClientProvider client={client}>
                <TranslationProvider>
                    <MemoryRouter
                        initialEntries={[
                            `/market-data/published-ir-surfaces/${blueprint}/${encodeURIComponent(asOf)}?tab=shape`,
                        ]}
                    >
                        <Routes>
                            <Route
                                path="/market-data/published-ir-surfaces/:blueprintId/:asOf"
                                element={<PublishedIrSurfacePage />}
                            />
                        </Routes>
                    </MemoryRouter>
                </TranslationProvider>
            </QueryClientProvider>,
        );
        expect(page).toContain('USD-SWAPTION');
        expect(page).toContain('normal_essvi');
        for (const level of LEVELS) expect(page).toContain(level);
        expect(page).toContain('Ladder');
        expect(page).toContain('Skew');
        expect(page).toContain('Surface');
        expect(page).toContain('Cube');
        // The ladder is the reading the page opens on, so its figures are there.
        expect(page).toContain('82.0');
    });
});

describe('the state an interest rate set is in', () => {
    it('reads the three states the record keeps', () => {
        expect(irSurfaceStateKey('published')).toBe('marketdata.surfaces.state.published');
        expect(irSurfaceStateKey('superseded')).toBe('marketdata.surfaces.state.superseded');
        expect(irSurfaceStateKey('withdrawn')).toBe('marketdata.surfaces.state.withdrawn');
    });
});
