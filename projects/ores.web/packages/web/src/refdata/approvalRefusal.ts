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

import type { InterpolationValues } from '../i18n/translate.js';

/**
 * One refusal the approval chain raises: the sentence the database states, and
 * the message that says it to a person.
 *
 * The sentences are those of refdata_product_approvals_create.sql. The database
 * names a level by its id, which a person cannot read, and the panel already
 * stands on that level's page, so the message names the product type and the
 * level that holds it and leaves the id out.
 */
interface Refusal {
    readonly sentence: RegExp;
    readonly key: string;
    readonly values: (found: RegExpExecArray) => InterpolationValues;
}

const typeOf = (found: RegExpExecArray): InterpolationValues => ({ type: found[1] ?? '' });

const REFUSALS: readonly Refusal[] = [
    {
        sentence: /^Party \S+ may not drop product type (\S+): a desk of the party permits it\.$/,
        key: 'refdata.records.productSet.refusal.deskPermits',
        values: typeOf,
    },
    {
        sentence: /^Party \S+ may not drop product type (\S+): a book of the party carries it\.$/,
        key: 'refdata.records.productSet.refusal.bookCarries',
        values: typeOf,
    },
    {
        sentence:
            /^Party \S+ may not start restricting: a desk permits product type (\S+), which the party would not permit\.$/,
        key: 'refdata.records.productSet.refusal.deskOutside',
        values: typeOf,
    },
    {
        sentence:
            /^Party \S+ may not start restricting: a book carries product type (\S+), which the party would not permit\.$/,
        key: 'refdata.records.productSet.refusal.bookOutside',
        values: typeOf,
    },
    {
        sentence:
            /^Book \S+ may not carry product type (\S+): the set it inherits permits nothing\.$/,
        key: 'refdata.records.productSet.refusal.inheritsNothing',
        values: typeOf,
    },
    {
        sentence: /^Book \S+ may not carry product type (\S+): the set it inherits permits (.+)\.$/,
        key: 'refdata.records.productSet.refusal.outsideInherited',
        values: (found) => ({ type: found[1] ?? '', set: found[2] ?? '' }),
    },
];

/**
 * The sentence the database raised, out of the text the store wraps it in.
 *
 * The store reports a refusal as its own label, the server's ERROR line and the
 * CONTEXT of the function that raised it, with the statement's parameters. Only
 * the sentence is a person's to read.
 */
export function raisedSentence(message: string): string {
    const raised = /ERROR:\s*([\s\S]*?)(?:\s*CONTEXT:[\s\S]*)?$/.exec(message);
    return (raised?.[1] ?? message).trim();
}

/**
 * What a refused save says to the person who pressed Save.
 *
 * A refusal the approval chain raises is said in the catalogue's words. Any other
 * is said as the sentence the database raised, without the store's wrapping, so a
 * refusal nobody wrote a message for still reads as a sentence.
 */
export function refusalWords(
    message: string,
    t: (key: string, values?: InterpolationValues) => string,
): string {
    const sentence = raisedSentence(message);
    for (const refusal of REFUSALS) {
        const found = refusal.sentence.exec(sentence);
        if (found !== null) {
            return t(refusal.key, refusal.values(found));
        }
    }
    return sentence;
}
