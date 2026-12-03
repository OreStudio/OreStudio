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
import { Link, useParams } from 'react-router';
import { api } from '../api/client.js';
import { useTranslation } from '../i18n/Provider.js';
import { AreaTrail, useAreaRoot } from '../shell/AreaTrail.js';
import {
    publishedCurvePath,
    publishedIrSurfacePath,
    publishedSurfacePath,
} from '../shell/paths.js';
import { Notice, PageHeader, Tag } from '../ui/Primitives.js';
import { formatDateTime } from '../ui/Time.js';
import { originLabelKey, usePartyName } from './PublicationsPage.js';
import { stateOf } from './publishedCurves.js';
import { useActIrSurfaces } from './PublishedIrSurfacesPage.js';
import { irSurfaceStateKey } from './PublishedIrSurfacesPage.js';
import { surfaceStateKey, useActSurfaces } from './PublishedSurfacesPage.js';

/**
 * One act of publishing, and every set it moved.
 *
 * The act states the party, the account, the instant and the market as-of; the
 * sets are the act's items and are read by the act's own id, so a person reads
 * what one firing published without guessing a window of instants. Each set opens
 * its record, which holds its comparison and history.
 *
 * This is the screen a notification about a published set opens: a notice says a
 * curve moved, and the act says what else moved with it.
 */
export function PublicationPage(): ReactNode {
    const { t, language } = useTranslation();
    const { id = '' } = useParams();
    const partyName = usePartyName();

    const act = useQuery({
        queryKey: ['publication', id],
        queryFn: () => api.publication(id),
        enabled: id !== '',
    });
    const surfaces = useActSurfaces(id);
    const irSurfaces = useActIrSurfaces(id);
    const sets = useQuery({
        queryKey: ['publication-sets', id],
        queryFn: () => api.publishedCurves({ publicationId: id, includeEnded: true, limit: 200 }),
        enabled: id !== '',
    });

    const trail = [
        ...useAreaRoot('marketdata'),
        { label: t('marketdata.publications.title'), to: '/market-data/publications' },
        { label: t('marketdata.publications.one') },
    ];

    if (act.isPending) {
        return <p className="text-sm text-ink-muted">{t('common.loading')}</p>;
    }
    if (act.isError) {
        return <Notice tone="error">{act.error.message}</Notice>;
    }

    const found = act.data;
    return (
        <div className="space-y-6">
            <AreaTrail area="marketdata" />
            <PageHeader
                title={t('marketdata.publications.one')}
                description={t('marketdata.publications.oneLead', {
                    at: formatDateTime(found.publishedAt, language),
                    by: found.publishedBy,
                })}
            />
            <div className="flex flex-wrap items-center gap-2">
                <Tag tone={found.originCode === 'scheduled' ? 'neutral' : 'accent'}>
                    {t(originLabelKey(found.originCode))}
                </Tag>
                <span className="text-sm text-ink-muted">
                    {t('marketdata.publications.party')}: {partyName(found.partyId)}
                </span>
                <span className="text-sm text-ink-muted">
                    {t('marketdata.publications.columns.asOf')}:{' '}
                    {formatDateTime(found.asOf, language)}
                </span>
            </div>

            <section className="rounded-md border border-line">
                <h2 className="border-b border-line px-4 py-2 text-xs font-semibold tracking-wide uppercase">
                    {t('marketdata.publications.sets')}
                    {sets.data !== undefined && (
                        <span className="ml-2 font-normal normal-case text-ink-muted">
                            {t('marketdata.publications.setCount', {
                                count: String(sets.data.total),
                            })}
                        </span>
                    )}
                </h2>
                {sets.isPending ? (
                    <p className="px-4 py-3 text-sm text-ink-muted">{t('common.loading')}</p>
                ) : sets.isError ? (
                    <p className="px-4 py-3 text-sm text-ink-muted">{sets.error.message}</p>
                ) : sets.data.sets.length === 0 ? (
                    <p className="px-4 py-3 text-sm text-ink-muted">
                        {t('marketdata.publications.noSets')}
                    </p>
                ) : (
                    <ul className="divide-y divide-line-subtle">
                        {sets.data.sets.map((set) => (
                            <li key={set.publish_id}>
                                <Link
                                    className="flex flex-wrap items-center gap-3 px-4 py-2 text-sm hover:bg-surface-hover"
                                    to={publishedCurvePath(set.curve, set.party)}
                                >
                                    <span className="font-mono text-xs text-accent">
                                        {set.curve}
                                    </span>
                                    <span className="text-ink-muted">{set.party}</span>
                                    <span className="text-ink-faint">
                                        {t('marketdata.published.asOfLead', {
                                            at: formatDateTime(set.as_of, language),
                                        })}
                                    </span>
                                    <span className="ml-auto text-xs text-ink-faint">
                                        {t(`marketdata.published.state.${stateOf(set)}`)}
                                    </span>
                                </Link>
                            </li>
                        ))}
                    </ul>
                )}
            </section>

            <section className="rounded-md border border-line">
                <h2 className="border-b border-line px-4 py-2 text-xs font-semibold tracking-wide uppercase">
                    {t('marketdata.surfaces.sets')}
                    {surfaces.data !== undefined && (
                        <span className="ml-2 font-normal normal-case text-ink-muted">
                            {t('marketdata.publications.setCount', {
                                count: String(surfaces.data.total),
                            })}
                        </span>
                    )}
                </h2>
                {surfaces.isPending ? (
                    <p className="px-4 py-3 text-sm text-ink-muted">{t('common.loading')}</p>
                ) : surfaces.isError ? (
                    <p className="px-4 py-3 text-sm text-ink-muted">{surfaces.error.message}</p>
                ) : surfaces.data.surfaces.length === 0 ? (
                    <p className="px-4 py-3 text-sm text-ink-muted">
                        {t('marketdata.surfaces.noSets')}
                    </p>
                ) : (
                    <ul className="divide-y divide-line-subtle">
                        {surfaces.data.surfaces.map((surface) => (
                            <li key={surface.publish_id}>
                                <Link
                                    className="flex flex-wrap items-center gap-3 px-4 py-2 text-sm hover:bg-surface-hover"
                                    to={publishedSurfacePath(surface.blueprint_id, surface.as_of)}
                                >
                                    <span className="font-mono text-xs text-accent">
                                        {surface.blueprint_name}
                                    </span>
                                    <span className="text-ink-muted">{surface.party}</span>
                                    <span className="text-ink-faint">
                                        {t('marketdata.published.asOfLead', {
                                            at: formatDateTime(surface.as_of, language),
                                        })}
                                    </span>
                                    <span className="ml-auto text-xs text-ink-faint">
                                        {t(surfaceStateKey(surface.state_code))}
                                    </span>
                                </Link>
                            </li>
                        ))}
                    </ul>
                )}
            </section>

            <section className="rounded-md border border-line">
                <h2 className="border-b border-line px-4 py-2 text-xs font-semibold tracking-wide uppercase">
                    {t('marketdata.irSurfaces.sets')}
                    {irSurfaces.data !== undefined && (
                        <span className="ml-2 font-normal normal-case text-ink-muted">
                            {t('marketdata.publications.setCount', {
                                count: String(irSurfaces.data.total),
                            })}
                        </span>
                    )}
                </h2>
                {irSurfaces.isPending ? (
                    <p className="px-4 py-3 text-sm text-ink-muted">{t('common.loading')}</p>
                ) : irSurfaces.isError ? (
                    <p className="px-4 py-3 text-sm text-ink-muted">{irSurfaces.error.message}</p>
                ) : irSurfaces.data.surfaces.length === 0 ? (
                    <p className="px-4 py-3 text-sm text-ink-muted">
                        {t('marketdata.irSurfaces.noSets')}
                    </p>
                ) : (
                    <ul className="divide-y divide-line-subtle">
                        {irSurfaces.data.surfaces.map((surface) => (
                            <li key={surface.publish_id}>
                                <Link
                                    className="flex flex-wrap items-center gap-3 px-4 py-2 text-sm hover:bg-surface-hover"
                                    to={publishedIrSurfacePath(surface.blueprint_id, surface.as_of)}
                                >
                                    <span className="font-mono text-xs text-accent">
                                        {surface.blueprint_name}
                                    </span>
                                    <span className="text-ink-muted">{surface.party}</span>
                                    <span className="text-ink-faint">
                                        {t('marketdata.published.asOfLead', {
                                            at: formatDateTime(surface.as_of, language),
                                        })}
                                    </span>
                                    <span className="ml-auto text-xs text-ink-faint">
                                        {t(irSurfaceStateKey(surface.state_code))}
                                    </span>
                                </Link>
                            </li>
                        ))}
                    </ul>
                )}
            </section>
        </div>
    );
}
