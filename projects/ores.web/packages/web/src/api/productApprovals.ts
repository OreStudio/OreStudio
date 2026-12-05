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

import { z } from 'zod';
import { request } from './transport.js';

/** One product type the catalogue states: the code a set names, and its name. */
export interface ProductTypeOption {
    readonly code: string;
    readonly name: string;
}

/**
 * The reads the approval screens make: the catalogue a set names its codes
 * from, and the set one book may carry as the chain resolves it.
 */
export const productApprovals = {
    /**
     * The product types one book may carry, as the chain from its party through
     * its desk resolves them. Null means no level restricts, so the book may
     * carry every type the catalogue states; an empty list means it may carry
     * none. The two are different facts and the screen says which.
     */
    async allowedProductTypes(bookId: string): Promise<readonly string[] | null> {
        const answer = z
            .object({ allowed_product_types: z.array(z.string()).nullable() })
            .parse(
                await request(`/api/books/${encodeURIComponent(bookId)}/product-approvals`, {
                    method: 'GET',
                }),
            );
        return answer.allowed_product_types;
    },

    /** The catalogue, by code and name, as the pickers and the tables draw it. */
    async productTypes(): Promise<readonly ProductTypeOption[]> {
        const answer = z
            .object({
                rows: z.array(z.object({ code: z.string(), name: z.string() })),
            })
            .parse(await request('/api/product-types', { method: 'GET' }));
        return answer.rows;
    },
};
