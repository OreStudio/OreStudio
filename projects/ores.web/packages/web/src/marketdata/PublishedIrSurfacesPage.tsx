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
import { api, type PublishedIrSurface } from '../api/client.js';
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
import { publishedIrSurfacePath } from '../shell/paths.js';
import { formatDateTime } from '../ui/Time.js';
import { healthColumn, healthFilterOf, readWithHealth, type WithHealth } from './listHealth.js';
import { usePartyName } from './PublicationsPage.js';

/**
 * The interest rate surfaces a party published.
 *
 * The list is the party's and the grid is the blueprint's, so a row states what a
 * person needs in order to choose a surface and nothing the surface itself holds:
 * the blueprint, the currency, what the quotes are, the model, the as-of, the
 * account and instant that published it, and the state it is in. The grid and the
 * fit's error belong to the screen an entry opens.
 */

/** How an interest rate surface's state reads, in the words the record keeps. */
export function irSurfaceStateKey(stateCode: string): string {
    if (stateCode === 'superseded') return 'marketdata.surfaces.state.superseded';
    if (stateCode === 'withdrawn') return 'marketdata.surfaces.state.withdrawn';
    return 'marketdata.surfaces.state.published';
}

function columnsOf(
    t: Translate,
    language: string,
    partyName: (id: string) => string,
): readonly ListColumn<WithHealth<PublishedIrSurface>>[] {
    return [
        {
            id: 'asOf',
            header: t('marketdata.surfaces.columns.asOf'),
            cell: (row) => (
                <Link
                    className="text-accent hover:underline"
                    to={publishedIrSurfacePath(row.blueprint_id, row.as_of)}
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
            id: 'currency',
            header: t('marketdata.irSurfaces.columns.currency'),
            cell: (row) => row.currency_code,
        },
        {
            id: 'quotes',
            header: t('marketdata.irSurfaces.columns.quotes'),
            cell: (row) => row.volatility_type,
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
            cell: (row) => t(irSurfaceStateKey(row.state_code)),
        },
    ];
}

function notesOf(t: Translate): readonly ListNote[] {
    return [{ tone: 'info', text: t('marketdata.irSurfaces.readOnly') }];
}

/** The list's reads, narrowed to the party the party filter names. */
export function sourceOf(
    t: Translate,
    partyFilter: ListFilter | undefined,
): ListSource<WithHealth<PublishedIrSurface>> {
    return {
        key: 'published-ir-surfaces',
        read: (page) =>
            readWithHealth(
                'ir_vol_surface',
                page,
                partyIdOf(page.filters) ?? '',
                t,
                async (publishIds) => {
                    const partyId = partyIdOf(page.filters) ?? '';
                    const answer = await api.publishedIrSurfaces({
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

export function PublishedIrSurfacesPage(): ReactNode {
    const { t, language } = useTranslation();
    const partyName = usePartyName();
    const scope = usePartyScope({
        label: t('marketdata.irSurfaces.columns.party'),
        all: t('marketdata.published.allParties'),
    });
    const trail = [...useAreaRoot('marketdata'), { label: t('marketdata.irSurfaces.title') }];
    if (scope.pending || scope.error !== null) {
        return (
            <ScreenFrame
                trail={<Crumbs parts={trail} />}
                title={t('marketdata.irSurfaces.title')}
                description={t('marketdata.irSurfaces.lead')}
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
            title={t('marketdata.irSurfaces.title')}
            lead={t('marketdata.irSurfaces.lead')}
            crumbs={trail}
            columns={
                scope.several ? columns : columns.filter((column) => column.id !== PARTY_COLUMN_ID)
            }
            notes={notesOf(t)}
            pathOf={(row) => publishedIrSurfacePath(row.blueprint_id, row.as_of)}
        />
    );
}

/** The read the act page makes, kept here so both screens read the same shape. */
export function useActIrSurfaces(publicationId: string) {
    return useQuery({
        queryKey: ['publication-ir-surfaces', publicationId],
        queryFn: () => api.publishedIrSurfaces({ publicationId, includeEnded: true, limit: 200 }),
        enabled: publicationId !== '',
    });
}
