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
 * FOR A PARTICULAR PURPOSE. See the GNU General Public License for more
 * details.
 *
 * You should have received a copy of the GNU General Public License along with
 * this program; if not, write to the Free Software Foundation, Inc., 51
 * Franklin Street, Fifth Floor, Boston, MA 02110-1301, USA.
 *
 */

/**
 * A trade's instrument as the page draws it, whatever its family.
 *
 * The route answers the row of the table the trade's type routes to and every
 * other row the instrument holds. Every family's row is a flat record of its
 * terms beside its keys and its audit, and a bond's row nests its instrument,
 * its issue and its options one level down. So one reading serves every
 * family: a scalar is a fact, a nested record is a group of facts, and an
 * array of records is a table.
 */

type Json = Readonly<Record<string, unknown>>;

/** One term of the instrument, named for a person. */
export interface TermFact {
    readonly key: string;
    readonly label: string;
    readonly value: string;
}

/** A record nested in the terms, such as a bond's issue. */
export interface TermGroup {
    readonly key: string;
    readonly label: string;
    readonly facts: readonly TermFact[];
}

/** Rows the instrument holds many of, such as a bond's legs. */
export interface TermTable {
    readonly key: string;
    readonly label: string;
    readonly columns: readonly TermFact[];
    readonly rows: readonly (readonly string[])[];
}

/** The instrument, read for the page. */
export interface InstrumentTerms {
    readonly facts: readonly TermFact[];
    readonly groups: readonly TermGroup[];
    readonly tables: readonly TermTable[];
}

/**
 * Members that say which trade and which version a row belongs to, or who
 * wrote it, rather than what was agreed.
 */
const BOOKKEEPING = new Set([
    'identity',
    'audit',
    'version',
    'trade_type_code',
    'modified_by',
    'performed_by',
    'change_reason_code',
    'change_commentary',
    'recorded_at',
    'valid_from',
    'valid_to',
]);

/** Identifiers a person reads, such as a security's, whatever form they take. */
const READ_IDENTIFIERS = new Set(['security_id']);

/** Whether a member is bookkeeping or a key that names another row, which is not a term. */
function isBookkeeping(key: string): boolean {
    if (READ_IDENTIFIERS.has(key)) {
        return false;
    }
    return BOOKKEEPING.has(key) || key === 'id' || key.endsWith('_id');
}

/** Whether a value is a row's uuid, which a person does not read. */
function isRowKey(value: string): boolean {
    return /^[0-9a-f]{8}-[0-9a-f]{4}-[0-9a-f]{4}-[0-9a-f]{4}-[0-9a-f]{12}$/i.test(value);
}

function isRecord(value: unknown): value is Json {
    return typeof value === 'object' && value !== null && !Array.isArray(value);
}

/** The member's name as a person reads it: bought_amount reads Bought amount. */
export function labelOf(key: string): string {
    const words = key.split('_').filter((word) => word !== '');
    if (words.length === 0) {
        return key;
    }
    const sentence = words.join(' ');
    return sentence.charAt(0).toUpperCase() + sentence.slice(1);
}

/** A scalar as text, or the empty string for a value that states nothing. */
function textOf(value: unknown): string {
    if (value === null || value === undefined) {
        return '';
    }
    if (typeof value === 'boolean') {
        return value ? 'Yes' : 'No';
    }
    if (typeof value === 'string' || typeof value === 'number') {
        return String(value);
    }
    return '';
}

/** The record's scalar terms that state something, in the order it states them. */
export function factsOf(record: Json): TermFact[] {
    const facts: TermFact[] = [];
    for (const [key, value] of Object.entries(record)) {
        if (isBookkeeping(key) || isRecord(value) || Array.isArray(value)) {
            continue;
        }
        const text = textOf(value);
        if (text !== '' && (READ_IDENTIFIERS.has(key) || !isRowKey(text))) {
            facts.push({ key, label: labelOf(key), value: text });
        }
    }
    return facts;
}

/** A table of records, with a column for every term any of them states. */
function tableOf(key: string, records: readonly unknown[]): TermTable | undefined {
    const rows = records.filter(isRecord);
    const columns: TermFact[] = [];
    for (const row of rows) {
        for (const fact of factsOf(row)) {
            if (!columns.some((column) => column.key === fact.key)) {
                columns.push({ ...fact, value: '' });
            }
        }
    }
    if (columns.length === 0) {
        return undefined;
    }
    return {
        key,
        label: labelOf(key),
        columns,
        rows: rows.map((row) => columns.map((column) => textOf(row[column.key]))),
    };
}

/**
 * The instrument the page draws from the routed row and the parts.
 *
 * A bond's row holds the instrument beside its issue, so its own terms are
 * those of its instrument and the issue is a group beside them. Every other
 * family's row is the instrument itself.
 */
export function instrumentTermsOf(
    terms: Json,
    parts: Readonly<Record<string, readonly unknown[]>>,
): InstrumentTerms {
    const instrument = isRecord(terms['instrument']) ? terms['instrument'] : terms;
    const groups: TermGroup[] = [];
    const tables: TermTable[] = [];
    const visit = (record: Json): void => {
        for (const [key, value] of Object.entries(record)) {
            if (isBookkeeping(key) || value === instrument) {
                continue;
            }
            if (isRecord(value)) {
                const facts = factsOf(value);
                if (facts.length > 0) {
                    groups.push({ key, label: labelOf(key), facts });
                }
            } else if (Array.isArray(value)) {
                const table = tableOf(key, value);
                if (table !== undefined) {
                    tables.push(table);
                }
            }
        }
    };
    visit(terms);
    if (instrument !== terms) {
        visit(instrument);
    }
    for (const [key, rows] of Object.entries(parts)) {
        const table = tableOf(key, rows);
        if (table !== undefined) {
            tables.push(table);
        }
    }
    return { facts: factsOf(instrument), groups, tables };
}
