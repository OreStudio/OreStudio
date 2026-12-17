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

import { readFileSync } from 'node:fs';
import { dirname, resolve } from 'node:path';
import { fileURLToPath } from 'node:url';
import { describe, expect, it } from 'vitest';
import { appliedRequestOf, decidersOf } from './RequestCommentary.js';

/** How the history learns of the request a change was applied for, and of who approved it. */

const ID = '01a2582f-93fe-707a-b22a-bd02620d27b4';

describe('the request a commentary names', () => {
    it('is read from the sentence the apply writes', () => {
        expect(appliedRequestOf(`Approval request ${ID}`)).toEqual({ requestId: ID, rest: '' });
    });

    it('keeps what the maker wrote after it', () => {
        expect(appliedRequestOf(`Approval request ${ID}: The desk closed`)).toEqual({
            requestId: ID,
            rest: 'The desk closed',
        });
    });

    it('is none for a commentary a person wrote', () => {
        expect(appliedRequestOf('Corrected the cost centre')).toBeNull();
        expect(appliedRequestOf(`Bumped by child book: Approval request ${ID}`)).toBeNull();
    });
});

describe('the sentence the server writes when it applies a request', () => {
    const SERVICE = resolve(
        dirname(fileURLToPath(import.meta.url)),
        '../../../../../ores.refdata/service/src/service',
    );

    it.each(['book_proposal.cpp', 'portfolio_proposal.cpp', 'counterparty_proposal.cpp'])(
        'is the one the history reads, in %s',
        (file) => {
            const source = readFileSync(resolve(SERVICE, file), 'utf8');

            expect(source).toContain('"Approval request " + request_id');
            expect(source).toMatch(/row\.change_commentary\.empty\(\) \? "" : ": " \+/);
        },
    );
});

describe('the people who approved a request', () => {
    it('are those who answered its parts, each named once', () => {
        const deciders = decidersOf({
            parts: [
                { decidedBy: 'leanne.shaw' },
                { decidedBy: 'sam.turnbull' },
                { decidedBy: 'leanne.shaw' },
            ],
            decision: { decidedBy: 'sam.turnbull' },
        });

        expect(deciders).toEqual(['leanne.shaw', 'sam.turnbull']);
    });

    it('is the one who decided it when it names no part', () => {
        expect(decidersOf({ parts: [], decision: { decidedBy: 'leanne.shaw' } })).toEqual([
            'leanne.shaw',
        ]);
    });

    it('is nobody for a request a rule closed', () => {
        expect(decidersOf({ parts: [{ decidedBy: '' }], decision: null })).toEqual([]);
    });
});
