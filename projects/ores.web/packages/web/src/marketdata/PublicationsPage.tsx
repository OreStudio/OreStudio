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

import type { ReactNode } from 'react';
import { Link } from 'react-router';
import { api, type PublicationAct } from '../api/client.js';
import { useTranslation } from '../i18n/Provider.js';
import type { Translate } from '../inbox/kinds.js';
import {
    RecordList,
    type ListColumn,
    type ListNote,
    type ListSource,
} from '../refdata/RecordList.js';
import { useAreaRoot } from '../shell/AreaTrail.js';
import { publicationPath } from '../shell/paths.js';
import { formatDateTime } from '../ui/Time.js';

/**
 * The acts of publishing, from a firing of the curve sweep or a person's publish.
 *
 * An act is why a set moved: it states the party, the account that ran it, the
 * instant it published at and the market as-of every set it moved was built at.
 * The list is the index of those rows, newest first; the row opens the act, which
 * names every set it moved.
 *
 * The row is not the sets. A firing of the sweep moved thirty-eight curves in one
 * act, and reading them here would make the list a page of sets with the same
 * four facts repeated. The act states the facts once and the record states the
 * items.
 */

/** How the cause of an act reads. */
export function originLabelKey(originCode: string): string {
    return originCode === 'scheduled'
        ? 'marketdata.publications.origin.scheduled'
        : 'marketdata.publications.origin.manual';
}

function columnsOf(t: Translate, language: string): readonly ListColumn<PublicationAct>[] {
    return [
        {
            id: 'publishedAt',
            header: t('marketdata.publications.columns.publishedAt'),
            cell: (row) => (
                <Link className="text-accent hover:underline" to={publicationPath(row.id)}>
                    {formatDateTime(row.publishedAt, language)}
                </Link>
            ),
        },
        {
            id: 'party',
            header: t('marketdata.publications.columns.party'),
            cell: (row) => row.partyId,
        },
        {
            id: 'publishedBy',
            header: t('marketdata.publications.columns.publishedBy'),
            cell: (row) => row.publishedBy,
        },
        {
            id: 'asOf',
            header: t('marketdata.publications.columns.asOf'),
            cell: (row) => formatDateTime(row.asOf, language),
        },
        {
            id: 'origin',
            header: t('marketdata.publications.columns.origin'),
            cell: (row) => t(originLabelKey(row.originCode)),
        },
    ];
}

/** What the list says about itself. */
function notesOf(t: Translate): readonly ListNote[] {
    return [{ tone: 'info', text: t('marketdata.publications.readOnly') }];
}

/**
 * Where the rows come from: the server reads the page, because the list is a
 * window on a log that grows every fifteen minutes.
 */
function sourceOf(t: Translate): ListSource<PublicationAct> {
    return {
        key: 'publications',
        read: async (page) => {
            const answer = await api.publications({
                offset: page.offset,
                limit: page.limit,
            });
            return { rows: answer.publications, total: answer.total };
        },
        search: false,
        sortable: [],
        mayAdd: false,
    };
}

export function PublicationsPage(): ReactNode {
    const { t, language } = useTranslation();
    const trail = [...useAreaRoot('marketdata'), { label: t('marketdata.publications.title') }];
    return (
        <RecordList
            source={sourceOf(t)}
            title={t('marketdata.publications.title')}
            lead={t('marketdata.publications.lead')}
            crumbs={trail}
            columns={columnsOf(t, language)}
            notes={notesOf(t)}
            pathOf={(row) => publicationPath(row.id)}
        />
    );
}
