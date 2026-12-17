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
import type { RecordRow } from '../api/client.js';
import { treeLines } from './portfolios.js';

/**
 * The order and the depth of the lines of the portfolio tree, read as a person
 * reads the screen: a name, and how far it is indented.
 */

function portfolio(id: string, parent: string | null): RecordRow {
    return { id, name: id, parent_portfolio_id: parent, version: 1 } as unknown as RecordRow;
}

function book(id: string, parent: string): RecordRow {
    return { id, name: id, parent_portfolio_id: parent, version: 1 } as unknown as RecordRow;
}

function drawn(lines: ReturnType<typeof treeLines>): readonly string[] {
    return lines.map(
        (line) => `${'  '.repeat(line.depth)}${line.kind} ${String(line.row['name'])}`,
    );
}

const PORTFOLIOS = [
    portfolio('Trading', 'Global'),
    portfolio('Global', null),
    portfolio('Banking', 'Global'),
    portfolio('Rates', 'Trading'),
];
const BOOKS = [book('Swaps', 'Rates'), book('Options', 'Rates'), book('Nostro', 'Banking')];

describe('the lines of the portfolio tree', () => {
    it('put each portfolio under its parent, its portfolios before its books, by name', () => {
        expect(drawn(treeLines(PORTFOLIOS, BOOKS, new Set()))).toEqual([
            'portfolio Global',
            '  portfolio Banking',
            '    book Nostro',
            '  portfolio Trading',
            '    portfolio Rates',
            '      book Options',
            '      book Swaps',
        ]);
    });

    it('keep a closed portfolio and hide all that is under it', () => {
        expect(drawn(treeLines(PORTFOLIOS, BOOKS, new Set(['Trading'])))).toEqual([
            'portfolio Global',
            '  portfolio Banking',
            '    book Nostro',
            '  portfolio Trading',
        ]);
    });

    it('mark only a portfolio that holds something as one that opens', () => {
        const lines = treeLines([...PORTFOLIOS, portfolio('Empty', 'Global')], BOOKS, new Set());
        const opens = lines.filter((line) => line.branches).map((line) => String(line.row['name']));

        expect(opens).toEqual(['Global', 'Banking', 'Trading', 'Rates']);
    });

    it('put a portfolio at the root when its parent is not among those read', () => {
        const lines = treeLines([portfolio('Desk', 'Hidden')], [book('Spot', 'Desk')], new Set());

        expect(drawn(lines)).toEqual(['portfolio Desk', '  book Spot']);
    });

    it('keep two portfolios that name each other as parent, the first by name at the root', () => {
        const lines = treeLines(
            [portfolio('Root', null), portfolio('Left', 'Right'), portfolio('Right', 'Left')],
            [book('Spot', 'Right')],
            new Set(),
        );

        expect(drawn(lines)).toEqual([
            'portfolio Root',
            'portfolio Left',
            '  portfolio Right',
            '    book Spot',
        ]);
    });
});
