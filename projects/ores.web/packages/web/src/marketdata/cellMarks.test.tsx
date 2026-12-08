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
import type { ProducedMeasure, ProducedObject } from '../api/client.js';
import { TranslationProvider } from '../i18n/Provider.js';
import { CellSign, marksAt, marksOf, marksOfRow, worstMark } from './cellMarks.js';
import { LineChart } from './LineChart.js';

function measure(patch: Partial<ProducedMeasure>): ProducedMeasure {
    return {
        code: 'forward_jump_worst',
        value: 0,
        limit: 0,
        sense: 'at_most',
        unit: 'rate',
        grade: 'amber',
        where: [],
        messages: [],
        ...patch,
    };
}

function curve(measures: readonly ProducedMeasure[]): ProducedObject {
    return {
        kind: 'curve',
        assetClass: 'rates',
        name: 'COP-IBR',
        subjectId: 'subject',
        publishId: 'publish',
        partyId: 'party',
        party: 'ACMCOR',
        asOf: '',
        builtAt: '',
        health: 'amber',
        ownHealth: 'amber',
        measures: [...measures],
        inputs: [],
        inherited: [],
        messages: [],
    } as ProducedObject;
}

describe('marksOf', () => {
    it('names each cell a measure doubts, with every measure that names it', () => {
        const marks = marksOf(
            curve([
                measure({ where: ['2Y', '5Y'] }),
                measure({ code: 'forward_floor', grade: 'red', where: ['5Y'] }),
            ]),
        );

        expect(marksAt(marks, '2Y')).toEqual([{ code: 'forward_jump_worst', grade: 'amber' }]);
        expect(marksAt(marks, '5Y')).toEqual([
            { code: 'forward_jump_worst', grade: 'amber' },
            { code: 'forward_floor', grade: 'red' },
        ]);
        expect(marksAt(marks, '10Y')).toEqual([]);
    });

    it('takes no cell from a green measure, and none from an object that is not read', () => {
        expect(marksOf(curve([measure({ grade: 'green', where: ['2Y'] })])).size).toBe(0);
        expect(marksOf(undefined).size).toBe(0);
    });

    it('gathers on a row the marks of the row and of its cells, and states each cell', () => {
        const marks = marksOf(
            curve([
                measure({ code: 'butterfly_arbitrage', where: ['1M'] }),
                measure({ code: 'fit_error_worst', grade: 'red', where: ['1M/25RR', '10M/ATM'] }),
            ]),
        );

        expect(marksOfRow(marks, '1M')).toEqual([
            { code: 'butterfly_arbitrage', grade: 'amber' },
            { code: 'fit_error_worst', grade: 'red', at: '1M/25RR' },
        ]);
        expect(marksOfRow(marks, '3M')).toEqual([]);
    });
});

describe('worstMark', () => {
    it('is red when any mark is red, amber otherwise, and nothing for no mark', () => {
        expect(worstMark([{ code: 'a', grade: 'amber' }])).toBe('amber');
        expect(
            worstMark([
                { code: 'a', grade: 'amber' },
                { code: 'b', grade: 'red' },
            ]),
        ).toBe('red');
        expect(worstMark([])).toBeUndefined();
    });
});

describe('CellSign', () => {
    it('states each measure and its grade, in the colour of the worst', () => {
        const html = renderToStaticMarkup(
            <TranslationProvider>
                <CellSign
                    marks={[
                        { code: 'forward_jump_worst', grade: 'amber' },
                        { code: 'a_measure_of_a_later_build', grade: 'red', at: '1M/25RR' },
                    ]}
                />
            </TranslationProvider>,
        );

        expect(html).toContain('data-mark="red"');
        expect(html).toContain('Amber: Worst jump of the forward rate');
        expect(html).toContain('Red: a_measure_of_a_later_build (1M/25RR)');
    });

    it('draws nothing for a cell no measure doubts', () => {
        const html = renderToStaticMarkup(
            <TranslationProvider>
                <CellSign marks={[]} />
            </TranslationProvider>,
        );

        expect(html).toBe('');
    });
});

describe('LineChart marks', () => {
    it('rings the point a mark names, and says what the mark states', () => {
        const html = renderToStaticMarkup(
            <LineChart
                label="A curve"
                format={(value) => value.toFixed(2)}
                categories={['1Y', '2Y', '5Y']}
                series={[{ points: [1, 2, 3], colour: '#000000' }]}
                marks={[{ at: 1, colour: '#b45309', title: 'Amber: Worst jump' }]}
            />,
        );

        expect(html).toContain('data-mark="1"');
        expect(html).toContain('<title>Amber: Worst jump</title>');
        expect(html).not.toContain('data-mark="0"');
    });

    it('rings nothing where the series holds no point', () => {
        const html = renderToStaticMarkup(
            <LineChart
                label="A curve"
                format={(value) => value.toFixed(2)}
                categories={['1Y', '2Y', '5Y']}
                series={[{ points: [1, null, 3], colour: '#000000' }]}
                marks={[{ at: 1, colour: '#b45309', title: 'Amber: Worst jump' }]}
            />,
        );

        expect(html).not.toContain('data-mark');
    });
});
