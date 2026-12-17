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
 */

import { QueryClient, QueryClientProvider } from '@tanstack/react-query';
import { renderToStaticMarkup } from 'react-dom/server';
import { describe, expect, it } from 'vitest';
import { TranslationProvider } from '../i18n/Provider.js';
import { MethodNote, noteFor, pageAddress, type MethodNoteRow } from './MethodNote.js';

function note(kind: string, version: number, name: string): MethodNoteRow {
    return {
        derivation_kind: kind,
        method_version: version,
        name,
        assumptions: `${name} assumes`,
        fits: `${name} fits`,
        does_not_fit: `${name} does not fit`,
        initialisation: `${name} starts`,
        knowledge_page: 'doc/knowledge/domain/a_method.org',
    };
}

const NOTES: readonly MethodNoteRow[] = [
    note('IR_VOL_DERIVATION', 4, 'Swaption v4'),
    note('IR_VOL_DERIVATION', 5, 'Swaption v5'),
    note('IR_CURVE_BOOTSTRAP', 0, 'Bootstrap'),
];

function render(kind: string, version: number): string {
    const client = new QueryClient();
    client.setQueryData(['records', 'derivation-method-notes'], NOTES);
    return renderToStaticMarkup(
        <QueryClientProvider client={client}>
            <TranslationProvider>
                <MethodNote kind={kind} version={version} />
            </TranslationProvider>
        </QueryClientProvider>,
    );
}

describe('the note beside a derived value', () => {
    it('reads the note of the version the value was stamped with, not the latest', () => {
        expect(noteFor(NOTES, 'IR_VOL_DERIVATION', 4)?.name).toBe('Swaption v4');
        expect(noteFor(NOTES, 'IR_VOL_DERIVATION', 5)?.name).toBe('Swaption v5');
    });

    it('explains every config version of a config-versioned kind with its note at 0', () => {
        expect(noteFor(NOTES, 'IR_CURVE_BOOTSTRAP', 12)?.name).toBe('Bootstrap');
    });

    it('finds no note for a method version that has none of its own', () => {
        expect(noteFor(NOTES, 'IR_VOL_DERIVATION', 6)).toBeUndefined();
    });

    it('links to the knowledge page on the published site', () => {
        expect(pageAddress('doc/knowledge/domain/a_method.org')).toBe(
            'https://orestudio.github.io/OreStudio/doc/knowledge/domain/a_method.html',
        );
    });

    it('shows the limits beside the value and the way to the method', () => {
        const html = render('IR_VOL_DERIVATION', 4);
        expect(html).toContain('Swaption v4');
        expect(html).toContain('Swaption v4 does not fit');
        expect(html).toContain('Swaption v4 starts');
        expect(html).not.toContain('Swaption v5');
        expect(html).toContain('doc/knowledge/domain/a_method.html');
    });

    it('shows the config-wide note for any version of a config-versioned kind', () => {
        expect(render('IR_CURVE_BOOTSTRAP', 12)).toContain('Bootstrap does not fit');
    });

    it('says so when no note explains the value', () => {
        expect(render('IR_VOL_DERIVATION', 6)).toContain(
            'No note explains IR_VOL_DERIVATION at version 6.',
        );
    });

    it('draws nothing for an observed value', () => {
        expect(render('OBSERVED', 0)).toBe('');
    });
});
