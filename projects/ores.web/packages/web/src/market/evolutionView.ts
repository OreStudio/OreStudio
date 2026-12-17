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

import type {
    CurveEvolution,
    CurveIdentity,
    CurveSnapshot,
    ListedSeries,
    PointProvenance,
} from '@ores/contracts';
import { fromWireTimestamp, wireInstantOf, type WireTimestamp } from '@ores/wire-protocol/browser';
import { tenorRank } from '../marketdata/curveBlueprintCheck.js';

/** What the person types to name an object. */
export interface IdentityForm {
    readonly asset: string;
    readonly scope: string;
    readonly instrumentType: string;
    readonly quoteType: string;
    /** One `name=value` per line, for the fields the type declares beyond the four. */
    readonly fields: string;
    /** The party a picked series belongs to. Empty when the identity is typed. */
    readonly partyId: string;
    /** The provider of a picked series. Empty when the identity is typed. */
    readonly providerCode: string;
}

/** The identity the form states, or the reason it does not state one. */
export type IdentityResult =
    | { readonly ok: true; readonly identity: CurveIdentity }
    | { readonly ok: false; readonly reason: 'missing' | 'field' };

/**
 * The typed identity the form names.
 *
 * The party is left empty, which asks across the parties the person may see. A
 * field line without an equals sign, or with an empty side, is refused, so a
 * typo does not become an identity that names nothing.
 */
export function identityOf(form: IdentityForm): IdentityResult {
    const asset = form.asset.trim();
    const scope = form.scope.trim();
    const instrumentType = form.instrumentType.trim();
    const quoteType = form.quoteType.trim();
    if (asset === '' || scope === '' || instrumentType === '' || quoteType === '') {
        return { ok: false, reason: 'missing' };
    }
    const fields: { name: string; text: string }[] = [];
    for (const line of form.fields.split('\n')) {
        const trimmed = line.trim();
        if (trimmed === '') {
            continue;
        }
        const at = trimmed.indexOf('=');
        const name = at < 0 ? '' : trimmed.slice(0, at).trim();
        const text = at < 0 ? '' : trimmed.slice(at + 1).trim();
        if (name === '' || text === '') {
            return { ok: false, reason: 'field' };
        }
        fields.push({ name, text });
    }
    return {
        ok: true,
        identity: {
            asset,
            scope,
            instrument_type: instrumentType,
            quote_type: quoteType,
            party_id: form.partyId,
            provider_code: form.providerCode,
            fields,
        },
    };
}

/** A day the person picked, as the first second it holds on the wire. */
export function startOfDay(day: string): string {
    return wireInstantOf(day, '00:00:00');
}

/** A day the person picked, as the last second it holds on the wire. */
export function endOfDay(day: string): string {
    return wireInstantOf(day, '23:59:59');
}

/** The range the two days state, or why they state none. */
export type RangeResult =
    | { readonly ok: true; readonly range: { readonly from: string; readonly to: string } }
    | { readonly ok: false; readonly reason: 'missing' | 'range' };

const DAY = /^\d{4}-\d{2}-\d{2}$/;

/**
 * The range from the first second of one day to the last second of another.
 *
 * An empty or malformed day is refused, so a cleared date input does not become
 * a request with a blank instant. Days are written year first, so the text order
 * is the time order.
 */
export function rangeOf(from: string, to: string): RangeResult {
    if (!DAY.test(from) || !DAY.test(to)) {
        return { ok: false, reason: 'missing' };
    }
    if (from > to) {
        return { ok: false, reason: 'range' };
    }
    return { ok: true, range: { from: startOfDay(from), to: endOfDay(to) } };
}

/** The label of a node: its coordinates in the order the shape declares them. */
export function nodeLabel(coordinates: readonly string[]): string {
    return coordinates.join(' / ');
}

/** One column of the matrix: a node, and the change it shows over the range. */
export interface MatrixColumn {
    readonly label: string;
    readonly status: string;
}

/** One row of the matrix: an instant, and a cell for every node. */
export interface MatrixRow {
    readonly as_of: WireTimestamp;
    /** An empty cell is a hole at that instant. */
    readonly cells: readonly string[];
}

export interface Matrix {
    readonly columns: readonly MatrixColumn[];
    readonly rows: readonly MatrixRow[];
}

/** The rank a tenor code that names no tenor takes, so it sorts after every tenor. */
const UNRANKED = Number.MAX_SAFE_INTEGER;

/**
 * The nodes in the order a person reads the shape: the short end first.
 *
 * A node is placed by its first coordinate, which for a curve is its only
 * coordinate and for a surface is its expiry. The nodes that share a first
 * coordinate keep the order the shape declares them in, so a strike grid reads
 * as the market writes it. A first coordinate that names no tenor, such as a
 * strike, ranks after every tenor.
 */
export function ladderOrder(nodes: CurveEvolution['nodes']): readonly number[] {
    const rankOf = (index: number): number => {
        const rank = tenorRank(nodes[index]?.coordinates[0] ?? '');
        return rank === 999 ? UNRANKED : rank;
    };
    return nodes.map((_node, index) => index).sort((left, right) => rankOf(left) - rankOf(right));
}

/**
 * The evolution as a timepoint per row and a node per column, in ladder order.
 *
 * A curve is a shape over tenors that moves over time, so the tenors run across
 * the page and the instants down it. Every instant carries a value for every
 * node, so no cell is guessed. An instant that lacks a value for a node gets an
 * empty cell, which the screen draws as a hole and not as a zero.
 */
export function matrixOf(evolution: CurveEvolution): Matrix {
    const order = ladderOrder(evolution.nodes);
    const columns = order.map((index) => ({
        label: nodeLabel(evolution.nodes[index]?.coordinates ?? []),
        status: evolution.nodes[index]?.status ?? '',
    }));
    const rows = evolution.instants.map((instant) => ({
        as_of: instant.as_of,
        cells: order.map((index) => instant.values[index] ?? ''),
    }));
    return { columns, rows };
}

/** A status, and how many nodes of the range carry it. */
export interface StatusCount {
    readonly status: string;
    readonly count: number;
}

/** The order the statuses are read in, from the one a node keeps to the one it never had. */
const STATUS_ORDER = ['persistent', 'added', 'dropped', 'intermittent', 'never_quoted'] as const;

/**
 * How many nodes carry each status, in the order the statuses are read.
 *
 * A node without a status is not counted, and a status the screen does not know
 * is read after the ones it does, so a newer server still states what it sent.
 */
export function statusCounts(matrix: Matrix): readonly StatusCount[] {
    const counts = new Map<string, number>();
    for (const column of matrix.columns) {
        if (column.status !== '') {
            counts.set(column.status, (counts.get(column.status) ?? 0) + 1);
        }
    }
    const known = STATUS_ORDER.filter((status) => counts.has(status)).map((status) => ({
        status,
        count: counts.get(status) ?? 0,
    }));
    const unknown = [...counts.keys()]
        .filter((status) => !(STATUS_ORDER as readonly string[]).includes(status))
        .sort()
        .map((status) => ({ status, count: counts.get(status) ?? 0 }));
    return [...known, ...unknown];
}

/** How many nodes hold a value at no instant of the range. */
export function neverQuoted(matrix: Matrix): number {
    return matrix.columns.filter((_column, index) =>
        matrix.rows.every((row) => row.cells[index] === ''),
    ).length;
}

/** The instant of a row, to the minute, read from the instant and not from its text. */
export function instantLabel(at: WireTimestamp): string {
    return fromWireTimestamp(at).toISOString().slice(0, 16).replace('T', ' ');
}

/**
 * Whether the object is a curve rather than a surface.
 *
 * A node of a curve names one coordinate, its tenor, so the nodes of the matrix
 * are the points of one line. A surface names two or more, and a line drawn
 * across its nodes would join a strike to the next expiry as if they were steps
 * of one shape.
 */
export function isCurve(evolution: CurveEvolution): boolean {
    return (
        evolution.nodes.length > 0 && evolution.nodes.every((node) => node.coordinates.length === 1)
    );
}

/** A cell as the number it states, or null for a hole or for text that is not a number. */
export function numberOf(cell: string): number | null {
    const value = Number(cell);
    return cell.trim() !== '' && Number.isFinite(value) ? value : null;
}

/** One curve of the history: the instant it holds, and a value for each node. */
export interface ShapeCurve {
    readonly as_of: WireTimestamp;
    readonly points: readonly (number | null)[];
}

/** How a curve of the history is drawn: the latest bold and green, the ones behind it grey. */
export interface ShapeStyle {
    readonly colour: string;
    readonly width: number;
    readonly opacity: number;
}

const LATEST_COLOUR = '#22C55E';
const EARLIER_COLOUR = '#8A9BAE';
/** The tone of the oldest curve drawn, so a curve of the history still reads against the page. */
const OLDEST_OPACITY = 0.2;

/**
 * How one curve of the history is drawn, the oldest first and the latest last.
 *
 * The latest curve is bold and green, as the Qt market simulator draws the newest
 * of its history. Every curve behind it is fainter than the one after it, so the
 * move between two publishes is a direction and not a wash: the oldest of n takes
 * {@link OLDEST_OPACITY} and the one before the latest takes almost full tone.
 */
export function shapeStyle(index: number, count: number): ShapeStyle {
    const latest = index >= count - 1;
    if (latest) {
        return { colour: LATEST_COLOUR, width: 2.5, opacity: 1 };
    }
    const behind = count > 1 ? (index + 1) / (count - 1) : 1;
    return {
        colour: EARLIER_COLOUR,
        width: 1,
        opacity: OLDEST_OPACITY + (1 - OLDEST_OPACITY) * behind * 0.7,
    };
}

export interface Shape {
    /** The tenors, short end first, as the bottom of the plot names them. */
    readonly categories: readonly string[];
    /** The curves drawn, the oldest first and the latest last. */
    readonly curves: readonly ShapeCurve[];
}

/**
 * The last `count` curves of the matrix, the latest last.
 *
 * A matrix that holds fewer instants than asked for draws the ones it holds, so
 * a short range still plots. A value that is not a number breaks the line rather
 * than being drawn as zero.
 */
export function shapeOf(matrix: Matrix, count: number): Shape {
    const rows = matrix.rows.slice(Math.max(0, matrix.rows.length - Math.max(1, count)));
    return {
        categories: matrix.columns.map((column) => column.label),
        curves: rows.map((row) => ({
            as_of: row.as_of,
            points: row.cells.map(numberOf),
        })),
    };
}

/** One node of the snapshot: its value, the age of that value, and where it came from. */
export interface NowRow {
    readonly label: string;
    readonly value: string;
    /** Seconds from the record time to the snapshot instant, or none for a hole. */
    readonly ageSeconds: number | undefined;
    readonly sourceKind: string;
    /** Who keyed a manual value, or the recipe that built a derived one; empty otherwise. */
    readonly detail: string;
}

/** The first characters of a recipe id, enough to tell two recipes apart on a row. */
const RECIPE_ID_SHOWN = 8;

function detailOf(provenance: PointProvenance | undefined): string {
    if (provenance === undefined) {
        return '';
    }
    if (provenance.source_kind === 'manual') {
        return provenance.modified_by;
    }
    if (provenance.source_kind === 'derived' && provenance.derivation_config_id !== '') {
        return `${provenance.derivation_config_id.slice(0, RECIPE_ID_SHOWN)} v${provenance.derivation_config_version}`;
    }
    return '';
}

function seconds(at: WireTimestamp): number {
    return fromWireTimestamp(at).getTime() / 1000;
}

/**
 * The snapshot as one row per node.
 *
 * A hole has an empty value and no age. A value whose record time is the epoch
 * has no age either, because the epoch is how an absent time is written. A node
 * the server gave no record time for has none either.
 */
export function nowRowsOf(snapshot: CurveSnapshot): readonly NowRow[] {
    const at = seconds(snapshot.as_of);
    return snapshot.nodes.map((node, index) => {
        const value = snapshot.values[index] ?? '';
        const recordedAt = snapshot.recorded_at[index];
        const recorded = recordedAt === undefined ? undefined : seconds(recordedAt);
        const absent = value === '' || recorded === undefined || recorded <= 0;
        return {
            label: nodeLabel(node.coordinates),
            value,
            ageSeconds: absent ? undefined : Math.max(0, at - recorded),
            sourceKind: snapshot.provenance[index]?.source_kind ?? '',
            detail: detailOf(snapshot.provenance[index]),
        };
    });
}

/** An age in the largest whole unit that fits, such as `45s`, `3h` or `2d`. */
export function formatAge(ageSeconds: number): string {
    const whole = Math.floor(ageSeconds);
    if (whole < 60) {
        return `${whole}s`;
    }
    if (whole < 3600) {
        return `${Math.floor(whole / 60)}m`;
    }
    if (whole < 86400) {
        return `${Math.floor(whole / 3600)}h`;
    }
    return `${Math.floor(whole / 86400)}d`;
}

/** Whether the evolution can draw the series: only a series with a declared shape has a grid. */
export function canBeShown(listed: ListedSeries): boolean {
    return listed.axes.length > 0;
}

/**
 * The form a picked series fills in, with its party and its provider kept so the read names
 * this series and not another provider's series of the same identity.
 */
export function formFrom(listed: ListedSeries): IdentityForm {
    const { asset, scope, instrument_type, quote_type, fields, party_id, provider_code } =
        listed.series_identity;
    return {
        asset,
        scope,
        instrumentType: instrument_type,
        quoteType: quote_type,
        fields: fields.map((field) => `${field.name}=${field.text}`).join('\n'),
        partyId: party_id,
        providerCode: provider_code,
    };
}
