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
 */

import { renderToStaticMarkup } from 'react-dom/server';
import { describe, expect, it } from 'vitest';
import type { DerivedIrCell, DerivedIrProjection } from '../api/client.js';
import { TranslationProvider } from '../i18n/Provider.js';
import { ProjectionBody, bp, cellAt, projectionTarget } from './ProjectionPanel.js';

function cell(expiry: string, term: string, implied: number): DerivedIrCell {
    return {
        expiry,
        term,
        window: 252,
        level: 0.008,
        expiry_factor: 1.1,
        atm: 0.0088,
        risk_premium: 0.1,
        implied_atm: implied,
        alpha: implied,
        rho: -0.2,
        nu: 0.4,
        quotes: [
            { strike: '-2', volatility: implied * 1.1 },
            { strike: 'ATM', volatility: implied },
            { strike: '+2', volatility: implied * 1.05 },
        ],
    };
}

const PROJECTION: DerivedIrProjection = {
    success: true,
    message: '',
    ccy: 'USD',
    as_of: '2026-12-14',
    method_version: 5,
    model: 'hull_white',
    mean_reversion: 0.05,
    expiries: ['1Y', '2Y'],
    terms: ['2Y', '5Y'],
    cells: [cell('1Y', '2Y', 0.00968), cell('1Y', '5Y', 0.0091), cell('2Y', '2Y', 0.0095)],
    refusals: ['USD 2Yx5Y: the window is longer than the history'],
    co_terminals: [
        {
            expiry: '1Y',
            term: '5Y',
            first_term: '2Y',
            second_expiry: '3Y',
            second_term: '3Y',
            residual: 0.0002,
        },
    ],
};

function render(projection: DerivedIrProjection, picked?: { expiry: string; term: string }) {
    return renderToStaticMarkup(
        <TranslationProvider>
            <ProjectionBody projection={projection} picked={picked} pick={() => undefined} />
        </TranslationProvider>,
    );
}

describe('the projection of a derived swaption surface', () => {
    it('reads the currency of a series and the cell of a quote from the URI', () => {
        expect(
            projectionTarget('oresmd://ir/USD?type=series&instrument=swaption&quote=rate_nvol'),
        ).toEqual({ ccy: 'USD', expiry: '', term: '' });
        expect(
            projectionTarget(
                'oresmd://ir/GBP?type=quote&instrument=swaption&quote=rate_nvol&expiry=1Y&term=5Y&dimension=ATM',
            ),
        ).toEqual({ ccy: 'GBP', expiry: '1Y', term: '5Y' });
        expect(projectionTarget('oresmd://fx/EUR?type=fixing&ccy=USD')).toBeUndefined();
    });

    it('states volatilities in basis points', () => {
        expect(bp(0.00968)).toBe('96.8');
    });

    it('finds a cell by its expiry and term, and none for a refused cell', () => {
        expect(cellAt(PROJECTION, '1Y', '5Y')?.implied_atm).toBe(0.0091);
        expect(cellAt(PROJECTION, '2Y', '5Y')).toBeUndefined();
    });

    it('draws the grid with a refused cell in place and its reason below', () => {
        const html = render(PROJECTION);
        expect(html).toContain('96.8');
        expect(html).toContain('91.0');
        expect(html).toContain('the window is longer than the history');
        expect(html).toContain('Select a cell to see how it was made.');
    });

    it('shows the chain of the selected cell, physical beside risk-neutral', () => {
        const html = render(PROJECTION, { expiry: '1Y', term: '2Y' });
        expect(html).toContain('How 1Y×2Y was made');
        expect(html).toContain('80.0');
        expect(html).toContain('88.0');
        expect(html).toContain('10.0%');
        expect(html).toContain('Risk premium, method version 5');
    });

    it('states no expiry factor for a cell whose level is zero', () => {
        const flat = { ...cell('1Y', '2Y', 0.0), level: 0, expiry_factor: 0, atm: 0 };
        const html = render({ ...PROJECTION, cells: [flat] }, { expiry: '1Y', term: '2Y' });
        expect(html).not.toContain('0.0000');
        expect(html).toContain('—');
    });

    it('shows the co-terminal residual as a measured number', () => {
        const html = render(PROJECTION);
        expect(html).toContain('1Y×5Y against 1Y×2Y and 3Y×3Y');
        expect(html).toContain('2.0');
    });

    it('says why when the derivation stated no surface', () => {
        expect(
            render({ ...PROJECTION, success: false, message: 'the source quotes no GBP' }),
        ).toContain('the source quotes no GBP');
    });
});
