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

import type { RunComparisonRowView } from '@ores/wire-protocol/browser';

/*
 * The comparison of two runs, cut into the parts the page draws. The service
 * classifies every key once; the page only sorts the rows and says which part
 * each belongs to.
 */

/** The parts of a comparison, each drawn as its own section. */
export interface ComparisonParts {
    /** The figures both runs hold. */
    readonly result: readonly RunComparisonRowView[];
    /** How long each run took and what it priced. */
    readonly execution: readonly RunComparisonRowView[];
    /** The keys, and the families, only one run holds. */
    readonly oneRun: readonly RunComparisonRowView[];
    /** The trades only one run failed to value. */
    readonly failed: readonly RunComparisonRowView[];
}

const ONE_RUN = new Set(['baseline_only', 'candidate_only', 'family_one_run_only']);
const FAILED = new Set(['failed_baseline_only', 'failed_candidate_only']);

/** The size of a row's change, a row with no change counting as the smallest. */
const sizeOf = (row: RunComparisonRowView): number =>
    row.change === null || !Number.isFinite(row.change) ? -1 : Math.abs(row.change);

/** Larger changes first; rows of one size keep the order the service gave. */
export function bySize(left: RunComparisonRowView, right: RunComparisonRowView): number {
    return sizeOf(right) - sizeOf(left);
}

/** The rows of a comparison, each in its part, the figures largest change first. */
export function partsOf(rows: readonly RunComparisonRowView[]): ComparisonParts {
    const result: RunComparisonRowView[] = [];
    const execution: RunComparisonRowView[] = [];
    const oneRun: RunComparisonRowView[] = [];
    const failed: RunComparisonRowView[] = [];
    for (const row of rows) {
        if (row.section === 'result') {
            result.push(row);
        } else if (row.section === 'execution') {
            execution.push(row);
        } else if (ONE_RUN.has(row.section)) {
            oneRun.push(row);
        } else if (FAILED.has(row.section)) {
            failed.push(row);
        }
    }
    return {
        result: result.sort(bySize),
        execution: execution.sort(bySize),
        oneRun,
        failed,
    };
}

/** What a row is about beyond its group: the scenario, the factor and the detail that are stated. */
export function qualifierOf(row: RunComparisonRowView): string {
    return [row.scenario, row.factor, row.detail].filter((part) => part !== '').join(' · ');
}

/** The value one side states: its figure, else its text, else nothing. */
export function sideValue(figure: number | null, text: string | null): string {
    if (figure !== null && Number.isFinite(figure)) {
        return formatFigure(figure);
    }
    return text ?? '';
}

/** A figure with as many places as it needs, up to six, grouped by thousands. */
export function formatFigure(figure: number): string {
    const magnitude = Math.abs(figure);
    const places = magnitude >= 1000 ? 2 : magnitude >= 1 ? 4 : 6;
    return figure.toLocaleString('en-GB', {
        minimumFractionDigits: 0,
        maximumFractionDigits: places,
    });
}

/** A change with its sign, so a fall and a rise read apart. */
export function formatChange(change: number | null): string {
    if (change === null || !Number.isFinite(change)) {
        return '';
    }
    const text = formatFigure(change);
    return change > 0 ? `+${text}` : text;
}

/** A relative change as a percentage, empty when the baseline was zero. */
export function formatPct(pct: number | null): string {
    if (pct === null || !Number.isFinite(pct)) {
        return '';
    }
    return `${pct > 0 ? '+' : ''}${pct.toFixed(2)}%`;
}
