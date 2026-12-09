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
import type { PublishedSurfaceGrid } from '../api/client.js';
import { TranslationProvider } from '../i18n/Provider.js';
import { PublishedSurfacePage, gridOf } from './PublishedSurfacePage.js';

const blueprint = '3f0d1c62-7b6a-4c4c-9d20-3a51b1c9f001';
const asOf = '2026-11-09T16:00:00Z';

const surface: PublishedSurfaceGrid = {
    blueprint_name: 'EUR/USD FX vanilla',
    model: 'svi',
    strike_convention: 'delta',
    delta_type: 'forward',
    stale: false,
    publish_request_id: '01a1c2f9-0929-7792-83b2-668856c67b19',
    as_of: asOf,
    series_id: '7d0d4d64-6c17-4c2f-a1c4-3f4d0b7a1f22',
    published_at: '2026-11-09T16:01:38Z',
    published_by: 'henry.jones',
    superseded_at: null,
    state: {
        publish_id: 'b8b1f2c4-1a2b-4c3d-8e9f-0a1b2c3d4e5f',
        state_code: 'published',
        ended_at: null,
        ended_by: '',
    },
    grid: {
        expiries: ['1M'],
        strikes: ['25R', 'ATM'],
        points: [
            { expiry: '1M', strike: '25R', volatility: 0.0812 },
            { expiry: '1M', strike: 'ATM', volatility: 0.0755 },
        ],
    },
};

function draw(set: PublishedSurfaceGrid = surface, tab = 'shape'): string {
    const client = new QueryClient();
    // The router decodes the address, so the page sees the instant, not its escape.
    client.setQueryData(['published-surface', blueprint, asOf], set);
    return renderToStaticMarkup(
        <QueryClientProvider client={client}>
            <TranslationProvider>
                <MemoryRouter
                    initialEntries={[
                        `/market-data/published-surfaces/${blueprint}/${encodeURIComponent(asOf)}?tab=${tab}`,
                    ]}
                >
                    <Routes>
                        <Route
                            path="/market-data/published-surfaces/:blueprintId/:asOf"
                            element={<PublishedSurfacePage />}
                        />
                    </Routes>
                </MemoryRouter>
            </TranslationProvider>
        </QueryClientProvider>,
    );
}

describe('the published surface page', () => {
    it('transposes the grid: an expiry a row, a strike a column', () => {
        expect(gridOf(surface)).toEqual([[0.0812, 0.0755]]);
        const page = draw();
        expect(page).toContain('25R');
        expect(page).toContain('ATM');
        expect(page).toContain('8.1200%');
        expect(page).toContain('7.5500%');
    });

    it('draws a grid of one expiry as its smile, and no plane', () => {
        const page = draw();
        expect(page).toContain('data-smile="1M"');
        expect(page).not.toContain('role="application"');
    });

    it('draws the surface a reader turns once the grid holds two expiries and two strikes', () => {
        const page = draw({
            ...surface,
            grid: {
                expiries: ['1M', '3M'],
                strikes: ['25R', 'ATM'],
                points: [
                    { expiry: '1M', strike: '25R', volatility: 0.0812 },
                    { expiry: '1M', strike: 'ATM', volatility: 0.0755 },
                    { expiry: '3M', strike: '25R', volatility: 0.0832 },
                    { expiry: '3M', strike: 'ATM', volatility: 0.0771 },
                ],
            },
        });
        expect(page).toContain('The surface: expiry across, strike in depth, volatility up.');
        expect(page).toContain('role="application"');
        expect(page).not.toContain('NaN');
        expect(page).toContain('data-smile="3M"');
    });

    it('draws no picture of a surface that holds no grid', () => {
        const page = draw({ ...surface, grid: { expiries: [], strikes: [], points: [] } });
        expect(page).not.toContain('data-smile');
        expect(page).toContain('This surface holds no grid.');
    });

    it('opens on the Dashboard, with the tabs of a produced object in the order of the map', () => {
        const page = draw(surface, 'dashboard');
        const order = ['Dashboard', 'Shape', 'Building it', 'Made from', 'Details'].map((title) =>
            page.indexOf(`>${title}</button>`),
        );
        expect(order.every((at) => at >= 0)).toBe(true);
        expect([...order].sort((a, b) => a - b)).toEqual(order);
        expect(page).toMatch(/aria-selected="true"[^>]*>Dashboard</);
        expect(page).not.toContain('8.1200%');
        expect(page).not.toContain('Take this set out of use');
    });

    it('offers the act that takes a set in use out of use', () => {
        const page = draw(surface, 'details');
        expect(page).toContain('Take this set out of use');
        expect(page).toContain('Why it leaves use');
        expect(page).toContain('Say why the set leaves use before you take it out of use.');
    });

    it('offers no act for a set that already left use, and states when and by whom', () => {
        const page = draw(
            {
                ...surface,
                state: {
                    ...surface.state,
                    state_code: 'withdrawn',
                    ended_at: '2026-11-09T18:00:00Z',
                    ended_by: 'a.silva',
                },
            },
            'details',
        );
        expect(page).not.toContain('Take this set out of use');
        expect(page).toContain('Out of use');
        expect(page).toContain('Left use');
        expect(page).toContain('a.silva');
    });
});
