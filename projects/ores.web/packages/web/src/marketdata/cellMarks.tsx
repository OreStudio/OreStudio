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

import type { ReactNode } from 'react';
import type { ProducedObject } from '../api/client.js';
import { useTranslation } from '../i18n/Provider.js';

const FIELD = 'marketdata.health';

/** One measure that doubts a cell, with the grade it gives the object. */
export interface CellMark {
    readonly code: string;
    readonly grade: 'amber' | 'red';
    /** The cell the measure names, where the mark is drawn on the row of the cell. */
    readonly at?: string;
}

/** The marks of an object, by the name of the cell as the measure states it. */
export type CellMarks = ReadonlyMap<string, readonly CellMark[]>;

/** The colour a mark of each grade is drawn in, on a plot and in a table. */
export const MARK_COLOUR = { amber: '#b45309', red: '#b91c1c' } as const;

const NO_MARKS: CellMarks = new Map();

/**
 * The cells the measures of an object name, each with the measures that name
 * it. A green measure names no cell. The name of a cell is the measure's own:
 * the tenor of a pillar of a curve, the point or the expiry of an FX surface,
 * the expiry and the term of a cell of an interest rate surface.
 */
export function marksOf(object: ProducedObject | undefined): CellMarks {
    if (object === undefined) return NO_MARKS;
    const marks = new Map<string, CellMark[]>();
    for (const measure of object.measures) {
        if (measure.grade === 'green') continue;
        for (const cell of measure.where) {
            const held = marks.get(cell) ?? [];
            held.push({ code: measure.code, grade: measure.grade });
            marks.set(cell, held);
        }
    }
    return marks;
}

/** The marks of the first of the names that has any: a cell, then its row. */
export function marksAt(marks: CellMarks, ...names: readonly string[]): readonly CellMark[] {
    for (const name of names) {
        const held = marks.get(name);
        if (held !== undefined) return held;
    }
    return [];
}

/**
 * The marks of a row: those that name the row and those that name a cell of
 * it, as `row/cell`. A mark of a cell states the cell, for a table that draws
 * no cell of that name: an FX surface measures the pillars it was quoted at,
 * and its grid is drawn at other strikes.
 */
export function marksOfRow(marks: CellMarks, row: string): readonly CellMark[] {
    const held: CellMark[] = [...(marks.get(row) ?? [])];
    for (const [name, cells] of marks) {
        if (!name.startsWith(`${row}/`)) continue;
        for (const mark of cells) held.push({ ...mark, at: name });
    }
    return held;
}

/** The worst grade among the marks of a cell, or nothing for a cell with none. */
export function worstMark(marks: readonly CellMark[]): 'amber' | 'red' | undefined {
    if (marks.length === 0) return undefined;
    return marks.some((mark) => mark.grade === 'red') ? 'red' : 'amber';
}

/** What the marks of a cell say: each measure with its grade. */
export function useMarkWords(): (marks: readonly CellMark[]) => string {
    const { t, has } = useTranslation();
    const nameOf = (code: string): string =>
        has(`${FIELD}.measure.${code}`) ? t(`${FIELD}.measure.${code}`) : code;
    return (marks) =>
        marks
            .map(
                (mark) =>
                    `${t(`${FIELD}.grade.${mark.grade}`)}: ${nameOf(mark.code)}` +
                    (mark.at === undefined ? '' : ` (${mark.at})`),
            )
            .join('; ');
}

/**
 * The marks of one cell as one sign beside its value. The sign is the colour of
 * the worst grade, and it states each measure and its grade to a pointer and to
 * a reader that does not see it.
 */
export function CellSign({ marks }: { readonly marks: readonly CellMark[] }): ReactNode {
    const sayOf = useMarkWords();
    const worst = worstMark(marks);
    if (worst === undefined) return null;
    const said = sayOf(marks);
    return (
        <span
            role="img"
            aria-label={said}
            title={said}
            data-mark={worst}
            className="ml-1 inline-block h-2 w-2 rounded-full align-middle"
            style={{ backgroundColor: MARK_COLOUR[worst] }}
        />
    );
}
