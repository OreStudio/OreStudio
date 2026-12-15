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

import { useQuery } from '@tanstack/react-query';
import type { ReactNode } from 'react';
import { z } from 'zod';
import { api, type RecordRow } from '../api/client.js';
import { useTranslation } from '../i18n/Provider.js';
import { Fact } from '../ui/Primitives.js';

const FIELD = 'marketdata.methodNote';

/** The published site keeps the repository's paths, with each page as HTML. */
const SITE = 'https://orestudio.github.io/OreStudio/';

const noteSchema = z.object({
    derivation_kind: z.string(),
    method_version: z.int(),
    name: z.string(),
    assumptions: z.string(),
    fits: z.string(),
    does_not_fit: z.string(),
    initialisation: z.string(),
    knowledge_page: z.string(),
});

export type MethodNoteRow = z.infer<typeof noteSchema>;

/**
 * The note that explains a value stamped with this kind and version: the note at
 * that version, or the note a kind keeps at version 0 when its stamped version
 * is a config's. The database's insert trigger resolves a note the same way, so
 * a value the store accepted has a note here.
 */
export function noteFor(
    notes: readonly MethodNoteRow[],
    kind: string,
    version: number,
): MethodNoteRow | undefined {
    const ofKind = notes.filter((note) => note.derivation_kind === kind);
    return (
        ofKind.find((note) => note.method_version === version) ??
        ofKind.find((note) => note.method_version === 0)
    );
}

/** The address of a knowledge page on the published site. */
export function pageAddress(path: string): string {
    return SITE + path.replace(/\.org$/, '.html');
}

/**
 * A row this screen cannot read is a disagreement between the screen and the
 * server, so the read fails rather than showing the value as one with no note.
 */
function parseNotes(rows: readonly RecordRow[]): readonly MethodNoteRow[] {
    return rows.map((row) => noteSchema.parse(row));
}

/**
 * How a derived value was made and what it cannot be trusted for, beside the
 * value. The note is read for the kind and the version the value was stamped
 * with, never for the method's latest version. An observed value is no
 * derivation and has no note.
 */
export function MethodNote({
    kind,
    version,
}: {
    readonly kind: string;
    readonly version: number;
}): ReactNode {
    const { t } = useTranslation();
    const derived = kind !== '' && kind !== 'OBSERVED';
    const notes = useQuery({
        queryKey: ['records', 'derivation-method-notes'],
        queryFn: async () => parseNotes(await api.records('derivation-method-notes')),
        enabled: derived,
    });
    if (!derived) {
        return null;
    }
    const note = notes.data === undefined ? undefined : noteFor(notes.data, kind, version);
    return (
        <section className="card space-y-3 p-6" aria-label={t(`${FIELD}.title`)}>
            <h2 className="text-sm font-medium">{t(`${FIELD}.title`)}</h2>
            {notes.isPending ? (
                <p className="text-sm text-ink-muted">{t(`${FIELD}.loading`)}</p>
            ) : notes.isError ? (
                <p className="text-sm text-ink-muted">{t(`${FIELD}.unread`)}</p>
            ) : note === undefined ? (
                <p className="text-sm text-warn">{t(`${FIELD}.missing`, { kind, version })}</p>
            ) : (
                <>
                    <p className="text-sm font-medium">{note.name}</p>
                    <dl className="grid gap-x-6 gap-y-3 sm:grid-cols-2">
                        <Fact label={t(`${FIELD}.assumptions`)} value={note.assumptions} />
                        <Fact label={t(`${FIELD}.initialisation`)} value={note.initialisation} />
                        <Fact label={t(`${FIELD}.fits`)} value={note.fits} />
                        <Fact label={t(`${FIELD}.doesNotFit`)} value={note.does_not_fit} />
                    </dl>
                    <a
                        className="text-sm text-accent hover:text-accent-bright"
                        href={pageAddress(note.knowledge_page)}
                        target="_blank"
                        rel="noreferrer"
                    >
                        {t(`${FIELD}.method`)}
                    </a>
                </>
            )}
        </section>
    );
}
