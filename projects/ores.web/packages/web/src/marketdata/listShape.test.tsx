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
import { shapeColumn } from './listShape.js';

const t = (key: string, values?: Record<string, unknown>): string =>
    values === undefined ? key : `${key} ${JSON.stringify(values)}`;

interface Row {
    readonly name: string;
    readonly shape: readonly number[];
}

function cellOf(row: Row): string {
    const column = shapeColumn<Row>(
        t as never,
        (one) => one.shape,
        (one) => `The shape of ${one.name}`,
    );
    return renderToStaticMarkup(<>{column.cell(row)}</>);
}

describe('shapeColumn', () => {
    it('draws the shape of a line and says what it shows', () => {
        const html = cellOf({ name: 'EURUSD', shape: [0.1, 0.12, 0.11] });

        expect(html).toContain('<svg');
        expect(html).toContain('aria-label="The shape of EURUSD"');
    });

    it('draws nothing for a line whose points were not read', () => {
        expect(cellOf({ name: 'EURUSD', shape: [] })).toBe('');
    });
});
