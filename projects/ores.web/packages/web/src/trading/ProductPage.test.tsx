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

import { describe, expect, it } from 'vitest';
import type { QueryClient } from '@tanstack/react-query';
import { Route } from 'react-router';
import type { ProductDescription } from '../api/products.js';
import { renderRecords } from '../refdata/testSupport.js';
import { textOf } from '../textOf.js';
import { ProductPage } from './ProductPage.js';

const SWAP: ProductDescription = {
    product: { code: 'Swap', name: 'Interest rate swap', construction: 'Swap' },
    element: 'SwapData',
    fields: [
        {
            typeName: 'Trade',
            name: 'maturity',
            label: 'Maturity',
            help: '',
            description: 'The date the swap ends.',
            valueDomain: 'date',
            isRequired: true,
            defaultText: '',
            format: '',
            xpath: '/Envelope/Trade/maturity',
        },
        {
            typeName: 'Trade',
            name: 'legs',
            label: 'Legs',
            help: 'The two legs of the swap.',
            description: '',
            valueDomain: 'string',
            isRequired: false,
            defaultText: '2',
            format: '',
            xpath: '',
        },
    ],
    inputs: [],
    codes: [],
    forms: [],
};

function page(seed: (client: QueryClient) => void): string {
    return renderRecords(
        '/trading/products/Swap',
        [],
        <Route path="/trading/products/:code" element={<ProductPage />} />,
        seed,
    );
}

describe('a product page', () => {
    it('names the product, its code, its construction and its ORE element', () => {
        const words = textOf(page((client) => client.setQueryData(['product', 'Swap'], SWAP)));

        expect(words).toContain('Interest rate swap');
        expect(words).toContain('Swap');
        expect(words).toContain('SwapData');
    });

    it('says what each field of its form asks for, with the default beside it', () => {
        const words = textOf(page((client) => client.setQueryData(['product', 'Swap'], SWAP)));

        expect(words).toContain('Maturity');
        expect(words).toContain('maturity');
        expect(words).toContain('The date the swap ends.');
        // A field with no description says what it is through its help.
        expect(words).toContain('The two legs of the swap.');
        expect(words).toContain('2');
    });

    it('says so when the catalogue states no fields for the product', () => {
        const words = textOf(
            page((client) =>
                client.setQueryData(['product', 'Swap'], {
                    ...SWAP,
                    fields: [],
                }),
            ),
        );

        expect(words).toContain('The catalogue states no fields for this product.');
    });
});
