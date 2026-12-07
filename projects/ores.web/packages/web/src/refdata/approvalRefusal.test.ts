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
import { enFlat } from '../i18n/locales/en.js';
import { createTranslator } from '../i18n/translate.js';
import { raisedSentence, refusalWords } from './approvalRefusal.js';

const { t } = createTranslator('en', enFlat, enFlat);

/** A refusal as the store reports it, which is what reached the panel. */
const wrapped = (sentence: string): string =>
    `Repository error: ores_q_83: ERROR:  ${sentence}\n` +
    'CONTEXT:  PL/pgSQL function ores_refdata_party_product_types_close_fn() line 18 at RAISE\n' +
    "unnamed portal with parameters: $1 = '66ca4b1b-5c57-44c4-9584-502fbe28a67d', $2 = 'Bond'";

const PARTY = '7c8b63e1-850b-4368-96b2-3d0ae3580a7b';

describe('raisedSentence', () => {
    it('keeps the sentence and drops the label, the context and the parameters', () => {
        expect(raisedSentence(wrapped('Something the database said.'))).toBe(
            'Something the database said.',
        );
    });

    it('leaves a message alone that carries no server error', () => {
        expect(raisedSentence('The session has ended.')).toBe('The session has ended.');
    });
});

describe('refusalWords', () => {
    it('says a dropped type a desk permits without the id of the party', () => {
        const words = refusalWords(
            wrapped(
                `Party ${PARTY} may not drop product type Bond: a desk of the party permits it.`,
            ),
            t,
        );
        expect(words).toBe(
            'A desk of this party permits Bond, so the party cannot drop it. Take it out of the desk first.',
        );
    });

    it('says a dropped type a book carries', () => {
        const words = refusalWords(
            wrapped(
                `Party ${PARTY} may not drop product type Swap: a book of the party carries it.`,
            ),
            t,
        );
        expect(words).toContain('A book of this party carries Swap');
    });

    it('names the set a book inherits when the book reaches past it', () => {
        const words = refusalWords(
            wrapped(
                `Book ${PARTY} may not carry product type Swaption: the set it inherits permits Bond, Swap.`,
            ),
            t,
        );
        expect(words).toBe(
            'This book cannot carry Swaption. The set it inherits permits only: Bond, Swap.',
        );
    });

    it('says a set that permits nothing as nothing, and not as a type called nothing', () => {
        const words = refusalWords(
            wrapped(
                `Book ${PARTY} may not carry product type Swap: the set it inherits permits nothing.`,
            ),
            t,
        );
        expect(words).toBe('This book cannot carry Swap. The set it inherits permits nothing.');
    });

    it('says a party that would start restricting below a desk or a book', () => {
        expect(
            refusalWords(
                `Party ${PARTY} may not start restricting: a desk permits product type Bond, which the party would not permit.`,
                t,
            ),
        ).toContain('A desk of this party permits Bond, which this set does not hold');
        expect(
            refusalWords(
                `Party ${PARTY} may not start restricting: a book carries product type Bond, which the party would not permit.`,
                t,
            ),
        ).toContain('A book of this party carries Bond, which this set does not hold');
    });

    it('says a refusal nobody wrote a message for as the sentence the database raised', () => {
        const words = refusalWords(wrapped('The row moved on since it was read.'), t);
        expect(words).toBe('The row moved on since it was read.');
    });
});
