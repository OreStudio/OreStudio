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

import { renderToStaticMarkup } from 'react-dom/server';
import { MemoryRouter } from 'react-router';
import { describe, expect, it } from 'vitest';
import type { IrCalibration, SurfaceResolution } from '../api/surfaceResolutions.js';
import { TranslationProvider } from '../i18n/Provider.js';
import type { ListedSeries } from '@ores/contracts';
import {
    alternativeSourcesOf,
    levelsOf,
    markedAddressOf,
    pinTargetOf,
    pointLabelOf,
    toBasisPoints,
} from './surfaceResolution.js';
import { Findings, Resolutions } from './SurfaceResolutionPage.js';

/**
 * The screen that resolves a surface's findings.
 *
 * What is checked is what the task asks: an outlier quote shows as a finding
 * with the quote to exclude, an excluded quote clears it, and every resolution
 * shows who recorded it and why.
 */

const OUTLIER =
    'oresmd://ir/USD?type=quote&instrument=swaption&quote=rate_nvol&expiry=10Y&term=2Y&dimension=Smile&strike_level=-1';

const OUTPUT =
    'oresmd://ir/USD?type=series&instrument=swaption&quote=rate_nvol&quote_tag=SURFACE-USD';

function calibration(overrides: Partial<IrCalibration>): IrCalibration {
    return {
        calibration_id: 'cccccccc-cccc-4ccc-8ccc-cccccccc0001',
        blueprint_name: 'USD-SWAPTION',
        as_of: '2026-12-13T17:30:00Z',
        max_cell_error: 0.000154,
        cells_beyond_tolerance: 1,
        cells: [
            {
                expiry: '10Y',
                term: '2Y',
                at_money: 0.0071,
                rho: -0.2,
                psi: 0.3,
                max_error: 0.000154,
                beyond_tolerance: true,
                quotes: 9,
                worst_quote: OUTLIER,
            },
            {
                expiry: '1Y',
                term: '5Y',
                at_money: 0.0082,
                rho: -0.1,
                psi: 0.2,
                max_error: 0.00003,
                beyond_tolerance: false,
                quotes: 9,
                worst_quote: '',
            },
        ],
        violations: [],
        missing: [],
        grid: [],
        excluded_quotes: [],
        overridden_points: [],
        pinned_parameters: [],
        source_series_id: '',
        output_series: OUTPUT,
        rolled_forward_from: null,
        ...overrides,
    };
}

function rendered(node: React.ReactNode): string {
    return renderToStaticMarkup(
        <TranslationProvider>
            <MemoryRouter>{node}</MemoryRouter>
        </TranslationProvider>,
    );
}

describe('the words the screen shows for a quote', () => {
    it('names a swaption quote by its expiry, term and level', () => {
        expect(pointLabelOf(OUTLIER)).toBe('10Y×2Y -1');
        expect(pointLabelOf(OUTLIER.replace('strike_level=-1', 'strike_level=2'))).toBe(
            '10Y×2Y +2',
        );
        expect(
            pointLabelOf(OUTLIER.replace('dimension=Smile&strike_level=-1', 'dimension=ATM')),
        ).toBe('10Y×2Y ATM');
    });

    it('shows an address it cannot read as it is', () => {
        expect(pointLabelOf('')).toBe('');
        expect(pointLabelOf('oresmd://ir/USD?type=quote')).toBe('oresmd://ir/USD?type=quote');
    });

    it('states an error in basis points', () => {
        expect(toBasisPoints(0.000154)).toBe('1.54');
    });
});

describe('the address of a surface point an override marks', () => {
    it('is the output series as a quote, with the point', () => {
        expect(markedAddressOf(OUTPUT, '5Y', '10Y', '-1')).toBe(
            'oresmd://ir/USD?type=quote&instrument=swaption&quote=rate_nvol&quote_tag=SURFACE-USD&expiry=5Y&term=10Y&dimension=Smile&strike_level=-1',
        );
        expect(markedAddressOf(OUTPUT, '5Y', '10Y', '+1')).toContain('strike_level=1');
        expect(markedAddressOf(OUTPUT, '5Y', '10Y', 'ATM')).toContain('&dimension=ATM');
    });

    it('is empty for a surface that is not a swaption surface', () => {
        expect(
            markedAddressOf(
                'oresmd://ir/USD?type=series&instrument=capfloor&quote=rate_nvol',
                '5Y',
                '6M',
                '0.03',
            ),
        ).toBe('');
    });

    it('offers the grid’s levels in its order', () => {
        expect(
            levelsOf([
                { strike_level: '-1' },
                { strike_level: 'ATM' },
                { strike_level: '-1' },
                { strike_level: '+1' },
            ]),
        ).toEqual(['-1', 'ATM', '+1']);
    });
});

describe('the findings of a calibration', () => {
    it('shows an outlier as a finding, with the quote to exclude', () => {
        const html = rendered(
            <Findings
                calibration={calibration({})}
                beyond={calibration({}).cells.filter((cell) => cell.beyond_tolerance)}
                onExclude={() => undefined}
                onOverride={() => undefined}
                onPin={() => undefined}
            />,
        );
        expect(html).toContain('10Y×2Y');
        expect(html).toContain('10Y×2Y -1');
        expect(html).toContain('1.54');
        expect(html).not.toContain('1Y×5Y');
    });

    it('clears the finding once the quote is excluded, and says what was left out', () => {
        const cleared = calibration({
            cells_beyond_tolerance: 0,
            max_cell_error: 0.000091,
            excluded_quotes: [OUTLIER],
        });
        const html = rendered(
            <Findings
                calibration={cleared}
                beyond={[]}
                onExclude={() => undefined}
                onOverride={() => undefined}
                onPin={() => undefined}
            />,
        );
        expect(html).toContain('Every cell fits within tolerance.');
        expect(html).toContain('Quotes left out: 10Y×2Y -1');
    });

    it('says which published surface a roll forward copied', () => {
        const html = rendered(
            <Findings
                calibration={calibration({ rolled_forward_from: '2026-12-13T17:16:31Z' })}
                beyond={[]}
                onExclude={() => undefined}
                onOverride={() => undefined}
                onPin={() => undefined}
            />,
        );
        expect(html).toContain('This candidate is a copy of the surface published at');
    });
});

function listed(id: string, provider: string, quoteTag?: string): ListedSeries {
    return {
        series_id: id,
        series_identity: {
            asset: 'USD',
            scope: 'ir',
            instrument_type: 'swaption',
            quote_type: 'rate_nvol',
            party_id: 'party-1',
            provider_code: provider,
            fields: quoteTag === undefined ? [] : [{ name: 'quote_tag', text: quoteTag }],
        },
        axes: [],
    };
}

describe('another source', () => {
    it('is a series that quotes what the source quotes, under another provider', () => {
        const series = [
            listed('A1', 'bloomberg'),
            listed('b2', 'ice'),
            listed('c3', 'tradeweb'),
            listed('d4', 'orestudio', 'SURFACE-USD'),
            {
                ...listed('e5', 'ice'),
                series_identity: {
                    ...listed('e5', 'ice').series_identity,
                    quote_type: 'rate_lnvol',
                },
            },
        ];
        const found = alternativeSourcesOf(series, 'a1');
        expect(found.source?.series_identity.provider_code).toBe('bloomberg');
        expect(found.others.map((one) => one.series_id)).toEqual(['b2', 'c3']);
    });

    it('is none when the list does not hold the source', () => {
        expect(alternativeSourcesOf([listed('b2', 'ice')], 'a1').others).toEqual([]);
    });
});

describe('a pin', () => {
    it('names its cell and parameter, and the screen reads it back', () => {
        expect(pinTargetOf('10Y', '2Y', 'rho')).toBe('expiry=10Y&term=2Y&parameter=rho');
        expect(pointLabelOf('expiry=10Y&term=2Y&parameter=psi')).toBe('10Y×2Y psi');
    });

    it('is offered on a cell beyond tolerance, and the findings say which parameters are pinned', () => {
        const html = rendered(
            <Findings
                calibration={calibration({
                    pinned_parameters: ['expiry=10Y&term=2Y&parameter=rho'],
                })}
                beyond={calibration({}).cells.filter((cell) => cell.beyond_tolerance)}
                onExclude={() => undefined}
                onOverride={() => undefined}
                onPin={() => undefined}
            />,
        );
        expect(html).toContain('Pin a parameter');
        expect(html).toContain('Parameters pinned: 10Y×2Y rho');
    });
});

describe('a cell a mark covers', () => {
    it('stays beyond tolerance and says it carries a mark', () => {
        const html = rendered(
            <Findings
                calibration={calibration({
                    overridden_points: [
                        'oresmd://ir/USD?type=quote&instrument=swaption&quote=rate_nvol&quote_tag=SURFACE-USD&expiry=10Y&term=2Y&dimension=Smile&strike_level=-1',
                    ],
                })}
                beyond={calibration({}).cells.filter((cell) => cell.beyond_tolerance)}
                onExclude={() => undefined}
                onOverride={() => undefined}
                onPin={() => undefined}
            />,
        );
        expect(html).toContain('Marked');
    });
});

describe('a thin cell and a marked point', () => {
    it('offers to mark a level the quotes leave empty, and says which points carry a mark', () => {
        const html = rendered(
            <Findings
                calibration={calibration({
                    missing: [{ expiry: '30Y', term: '30Y', missing_levels: ['-1', '+1'] }],
                    overridden_points: [
                        'oresmd://ir/USD?type=quote&instrument=swaption&quote=rate_nvol&quote_tag=SURFACE-USD&expiry=5Y&term=10Y&dimension=Smile&strike_level=-1',
                    ],
                })}
                beyond={[]}
                onExclude={() => undefined}
                onOverride={() => undefined}
                onPin={() => undefined}
            />,
        );
        expect(html).toContain('30Y×30Y');
        expect(html).toContain('-1, +1');
        expect(html).toContain('Mark a point');
        expect(html).toContain('Points marked: 5Y×10Y -1');
    });
});

describe('the resolutions that stand', () => {
    it('shows who recorded each resolution and why', () => {
        const resolution: SurfaceResolution = {
            id: 'dddddddd-dddd-4ddd-8ddd-dddddddd0001',
            version: 1,
            blueprint_id: '5cda78cf-485e-52ac-9980-a58853c760b3',
            as_of: '2026-12-13T17:30:00Z',
            target: OUTLIER,
            resolution_kind: 'exclude_quote',
            surface_kind: 'ir_vol_surface',
            modified_by: 'p.nakamura',
            value: 0,
            change_reason_code: 'surface.outlier_quote',
            change_commentary: 'The quote is far from the rest of the smile.',
            recorded_at: '2026-12-13T17:31:00Z',
        };
        const html = rendered(
            <Resolutions
                resolutions={[resolution]}
                error={undefined}
                onWithdraw={() => undefined}
            />,
        );
        expect(html).toContain('p.nakamura');
        expect(html).toContain('surface.outlier_quote');
        expect(html).toContain('The quote is far from the rest of the smile.');
        expect(html).toContain('Exclude a quote');
    });

    it('says when no resolution stands', () => {
        const html = rendered(
            <Resolutions resolutions={[]} error={undefined} onWithdraw={() => undefined} />,
        );
        expect(html).toContain('No resolution stands for this as-of.');
    });
});
