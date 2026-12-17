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
import type { ProducedLack } from '../api/client.js';
import { TranslationProvider } from '../i18n/Provider.js';
import { NotSetUpList, NotSetUpNotices, stoppedBy } from './notSetUp.js';

function lack(patch: Partial<ProducedLack>): ProducedLack {
    return {
        kind: 'funding_curve',
        key: 'HUF',
        objectKind: 'fx_forward',
        assetClass: 'fx',
        partyId: 'party-a',
        party: 'ACMCOR',
        objects: ['EUR/HUF', 'USD/HUF'],
        ...patch,
    };
}

const lacks: readonly ProducedLack[] = [
    lack({}),
    lack({ key: 'NOK', objects: ['EUR/NOK'] }),
    lack({ kind: 'fx_spot', key: 'XPT/USD', objects: ['XPT/USD'] }),
    lack({ partyId: 'party-b', party: 'ACCOUK' }),
];

function draw(node: ReactNode): string {
    return renderToStaticMarkup(
        <TranslationProvider>
            <MemoryRouter>{node}</MemoryRouter>
        </TranslationProvider>,
    );
}

describe('stoppedBy', () => {
    it('counts the objects of each party that lack one kind of input', () => {
        expect(stoppedBy(lacks, 'funding_curve')).toBe(5);
        expect(stoppedBy(lacks, 'fx_spot')).toBe(1);
        expect(stoppedBy(lacks, 'curve')).toBe(0);
    });

    it('counts an object once when two inputs of one kind stop it', () => {
        const both = [
            lack({ key: 'HUF', objects: ['HUF/NOK'] }),
            lack({ key: 'NOK', objects: ['HUF/NOK'] }),
        ];

        expect(stoppedBy(both, 'funding_curve')).toBe(1);
    });
});

describe('NotSetUpNotices', () => {
    it('draws one line for each kind of input, with its count and the way to the list', () => {
        const html = draw(<NotSetUpNotices lacks={lacks} />);

        expect(html).toContain(
            '5 objects were never built: a currency of them has no funding curve.',
        );
        expect(html).toContain('1 object was never built: no spot was observed for it.');
        expect(html).toContain('href="/market-data/readiness#not-set-up"');
        expect(html).not.toContain('EUR/HUF');
    });

    it('draws nothing when every party is set up', () => {
        expect(draw(<NotSetUpNotices lacks={[]} />)).toBe('');
    });
});

describe('NotSetUpList', () => {
    it('lists each missing input with the objects it stops, and names the party of each', () => {
        const html = draw(<NotSetUpList lacks={lacks} />);

        expect(html).toContain('No funding curve');
        expect(html).toContain('HUF');
        expect(html).toContain('EUR/HUF, USD/HUF');
        expect(html).toContain('Stops 2 objects');
        expect(html).toContain('No spot');
        expect(html).toContain('XPT/USD');
        expect(html).toContain('ACMCOR');
        expect(html).toContain('ACCOUK');
    });

    it('leaves the party out when one party holds every lack', () => {
        const html = draw(
            <NotSetUpList lacks={lacks.filter((one) => one.partyId === 'party-a')} />,
        );

        expect(html).not.toContain('ACMCOR');
    });

    it('says that every object has its inputs when no party lacks one', () => {
        expect(draw(<NotSetUpList lacks={[]} />)).toContain(
            'Every object the parties ask for has its inputs.',
        );
    });
});
