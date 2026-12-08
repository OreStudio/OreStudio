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

import { describe, expect, it } from 'vitest';
import { renderToStaticMarkup } from 'react-dom/server';
import type { ReactNode } from 'react';
import { MemoryRouter } from 'react-router';
import type { FixingSeriesSource } from '../api/client.js';
import { TranslationProvider } from '../i18n/Provider.js';
import { SeriesSources } from './seriesSources.js';

const OPTION = 'oresmd://fx/USD?type=series&instrument=fx_option&quote=rate_lnvol&ccy=CAD';

function source(patch: Partial<FixingSeriesSource>): FixingSeriesSource {
    return {
        series_id: 'series-a',
        oresmd_uri: OPTION,
        provider_code: 'orestudio',
        derivation_kind: 'OBSERVED',
        points: 35,
        ...patch,
    };
}

function draw(node: ReactNode): string {
    return renderToStaticMarkup(
        <TranslationProvider>
            <MemoryRouter>{node}</MemoryRouter>
        </TranslationProvider>,
    );
}

describe('SeriesSources', () => {
    it('lists each source as the way to its own page, with what makes it', () => {
        const html = draw(
            <SeriesSources
                derived
                read
                asOf="2026-12-08T00:37:46Z"
                sources={[
                    source({}),
                    source({
                        series_id: 'series-b',
                        oresmd_uri: 'oresmd://ir/USD?type=series&instrument=discount',
                        derivation_kind: 'IR_CURVE_BOOTSTRAP',
                        points: 1,
                    }),
                ]}
            />,
        );

        expect(html).toContain(
            `href="/market-data/fixings?uri=${encodeURIComponent(OPTION)}&amp;provider=orestudio"`,
        );
        expect(html).toContain('Read by 35 points');
        expect(html).toContain('Read by 1 point');
        expect(html).toContain('ir curve bootstrap');
        expect(html).toContain('2026-12-08T00:37:46Z');
    });

    it('names a source the caller cannot read by its id, with no link', () => {
        const html = draw(
            <SeriesSources derived read asOf={null} sources={[source({ oresmd_uri: '' })]} />,
        );

        expect(html).toContain('series-a');
        expect(html).not.toContain('href=');
    });

    it('says that a series that arrives ends the trace', () => {
        const html = draw(<SeriesSources derived={false} read asOf={null} sources={[]} />);

        expect(html).toContain('This series arrives');
    });

    it('says that the sources were not read, and not that there is none', () => {
        const html = draw(<SeriesSources derived read={false} asOf={null} sources={[]} />);

        expect(html).toContain('The sources of this series were not read.');
        expect(html).not.toContain('The store names no source');
    });

    it('says that the store names no source for a derived series without lineage', () => {
        const html = draw(<SeriesSources derived read asOf={null} sources={[]} />);

        expect(html).toContain('The store names no source');
    });
});
