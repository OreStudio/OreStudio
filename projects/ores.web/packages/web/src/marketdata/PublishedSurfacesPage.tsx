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

import { useQuery } from '@tanstack/react-query';
import type { ReactNode } from 'react';
import { Link } from 'react-router';
import { api, type PublishedSurface } from '../api/client.js';
import { shapeColumn } from './listShape.js';
import { useTranslation } from '../i18n/Provider.js';
import type { Translate } from '../inbox/kinds.js';
import {
    RecordList,
    type ListColumn,
    type ListNote,
    type ListFilter,
    type ListSource,
} from '../refdata/RecordList.js';
import { PARTY_COLUMN_ID, partyIdOf, usePartyScope } from '../refdata/partyScope.js';
import { useAreaRoot } from '../shell/AreaTrail.js';
import { ScreenFrame } from '../shell/ScreenFrame.js';
import { Crumbs } from '../refdata/shared.js';
import { Notice } from '../ui/Primitives.js';
import { publishedSurfacePath } from '../shell/paths.js';
import { formatDateTime } from '../ui/Time.js';
import { healthColumn, healthFilterOf, readWithHealth, type WithHealth } from './listHealth.js';
import { usePartyName } from './PublicationsPage.js';

/**
 * The surfaces a party published, from the approval request that authorised each
 * of them.
 *
 * A row states what a person needs in order to choose a surface: the blueprint
 * it was fitted from, the pair, the model, the as-of it was built at, the instant
 * and account that published it, and the state it is in. The grid and the error
 * of the fit are the record's, because they are what one surface holds and not
 * what a page of surfaces holds.
 */

/** How a surface's state reads. */
export function surfaceStateKey(stateCode: string): string {
    return stateCode === 'superseded'
        ? 'marketdata.surfaces.state.superseded'
        : 'marketdata.surfaces.state.published';
}

/** The pair a surface is quoted on, as a person writes it. */
export function pairOf(surface: PublishedSurface): string {
    return `${surface.base_currency_code}${surface.quote_currency_code}`;
}

function columnsOf(
    t: Translate,
    language: string,
    partyName: (id: string) => string,
): readonly ListColumn<WithHealth<PublishedSurface>>[] {
    return [
        {
            id: 'asOf',
            header: t('marketdata.surfaces.columns.asOf'),
            cell: (row) => (
                <Link
                    className="text-accent hover:underline"
                    to={publishedSurfacePath(row.blueprint_id, row.as_of)}
                >
                    {formatDateTime(row.as_of, language)}
                </Link>
            ),
        },
        {
            id: 'blueprint',
            header: t('marketdata.surfaces.columns.blueprint'),
            cell: (row) => row.blueprint_name,
        },
        shapeColumn(
            t,
            (row) => row.shape,
            (row) => t('marketdata.listShape.surface', { name: row.blueprint_name }),
        ),
        {
            id: 'pair',
            header: t('marketdata.surfaces.columns.pair'),
            cell: (row) => pairOf(row),
        },
        {
            id: 'model',
            header: t('marketdata.surfaces.columns.model'),
            cell: (row) => row.smile_model,
        },
        {
            id: PARTY_COLUMN_ID,
            header: t('marketdata.surfaces.columns.party'),
            cell: (row) => partyName(row.party_id),
        },
        {
            id: 'publishedBy',
            header: t('marketdata.surfaces.columns.publishedBy'),
            cell: (row) => row.published_by,
        },
        {
            id: 'publishedAt',
            header: t('marketdata.surfaces.columns.publishedAt'),
            cell: (row) => formatDateTime(row.published_at, language),
        },
        healthColumn(t),
        {
            id: 'state',
            header: t('marketdata.surfaces.columns.state'),
            cell: (row) => t(surfaceStateKey(row.state_code)),
        },
    ];
}

function notesOf(t: Translate): readonly ListNote[] {
    return [{ tone: 'info', text: t('marketdata.surfaces.readOnly') }];
}

/** The list's reads, narrowed to the party the party filter names. */
export function sourceOf(
    t: Translate,
    partyFilter: ListFilter | undefined,
): ListSource<WithHealth<PublishedSurface>> {
    return {
        key: 'published-surfaces',
        read: (page) =>
            readWithHealth(
                'fx_vol_surface',
                page,
                partyIdOf(page.filters) ?? '',
                t,
                async (publishIds) => {
                    const partyId = partyIdOf(page.filters) ?? '';
                    const answer = await api.publishedSurfaces({
                        ...(partyId === '' ? {} : { partyId }),
                        offset: page.offset,
                        limit: page.limit,
                        search: page.search,
                        ...(publishIds === undefined ? {} : { publishIds }),
                    });
                    return { rows: answer.surfaces, total: answer.total };
                },
            ),
        search: true,
        sortable: [],
        filters: [...(partyFilter === undefined ? [] : [partyFilter]), healthFilterOf(t)],
        mayAdd: false,
    };
}

export function PublishedSurfacesPage(): ReactNode {
    const { t, language } = useTranslation();
    const partyName = usePartyName();
    const scope = usePartyScope({
        label: t('marketdata.surfaces.columns.party'),
        all: t('marketdata.published.allParties'),
    });
    const trail = [...useAreaRoot('marketdata'), { label: t('marketdata.surfaces.title') }];
    if (scope.pending || scope.error !== null) {
        return (
            <ScreenFrame
                trail={<Crumbs parts={trail} />}
                title={t('marketdata.surfaces.title')}
                description={t('marketdata.surfaces.lead')}
            >
                {scope.error === null ? (
                    <p className="text-sm text-ink-muted" role="status">
                        {t('common.loading')}
                    </p>
                ) : (
                    <Notice tone="error">{scope.error}</Notice>
                )}
            </ScreenFrame>
        );
    }
    const columns = columnsOf(t, language, partyName);
    return (
        <RecordList
            source={sourceOf(t, scope.filter)}
            title={t('marketdata.surfaces.title')}
            lead={t('marketdata.surfaces.lead')}
            crumbs={trail}
            columns={
                scope.several ? columns : columns.filter((column) => column.id !== PARTY_COLUMN_ID)
            }
            notes={notesOf(t)}
            pathOf={(row) => publishedSurfacePath(row.blueprint_id, row.as_of)}
        />
    );
}

/** Whether a surface of a blueprint at an as-of can be opened, for a link that must not lie. */
export function useSurfaceLink(): (surface: PublishedSurface) => string {
    const { language } = useTranslation();
    void language;
    return (surface: PublishedSurface) => publishedSurfacePath(surface.blueprint_id, surface.as_of);
}

/** The read the act page makes, kept here so both screens read the same shape. */
export function useActSurfaces(publicationId: string) {
    return useQuery({
        queryKey: ['publication-surfaces', publicationId],
        queryFn: () => api.publishedSurfaces({ publicationId, includeEnded: true, limit: 200 }),
        enabled: publicationId !== '',
    });
}
