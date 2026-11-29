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
import { useParams } from 'react-router';
import { api, type PublishedSurfaceGrid } from '../api/client.js';
import { useTranslation } from '../i18n/Provider.js';
import { AreaTrail } from '../shell/AreaTrail.js';
import { Notice, PageHeader, Tag } from '../ui/Primitives.js';
import { formatDateTime } from '../ui/Time.js';

/**
 * One published volatility surface, exactly as it was published.
 *
 * The read answers the newest set of the blueprint at or before the as-of, with
 * the grid it was fitted on and the convention its strikes are read under. A
 * cell the calibration left empty is drawn empty and never as a zero, because a
 * volatility nobody fitted and a volatility of nought are different facts.
 */

/** The cells of the grid, an expiry's vols in the blueprint's strike order. */
export function gridOf(
    surface: PublishedSurfaceGrid,
): readonly (readonly (number | undefined)[])[] {
    return surface.expiries.map((expiry) =>
        surface.strikes.map((strike) => {
            const found = surface.points.find(
                (point) => point.expiry === expiry && point.strike === strike,
            );
            return found === undefined ? undefined : found.volatility;
        }),
    );
}

/** A volatility as a person reads it: a percentage, at four places. */
function percent(value: number): string {
    return `${(value * 100).toFixed(4)}%`;
}

export function PublishedSurfacePage(): ReactNode {
    const { t, language } = useTranslation();
    const { blueprintId = '', asOf = '' } = useParams();
    const surface = useQuery({
        queryKey: ['published-surface', blueprintId, asOf],
        queryFn: () => api.publishedSurface({ blueprintId, asOf: decodeURIComponent(asOf) }),
        enabled: blueprintId !== '' && asOf !== '',
    });

    if (surface.isPending) {
        return <p className="text-sm text-ink-muted">{t('common.loading')}</p>;
    }
    if (surface.isError) {
        return <Notice tone="error">{surface.error.message}</Notice>;
    }
    const found = surface.data;
    const grid = gridOf(found);
    return (
        <div className="space-y-6">
            <div>
                <AreaTrail
                    area="marketdata"
                    screen={t('marketdata.surfaces.one')}
                    steps={[
                        {
                            label: t('marketdata.surfaces.title'),
                            to: '/market-data/published-surfaces',
                        },
                    ]}
                />
                <PageHeader
                    title={found.blueprint_name}
                    description={t('marketdata.surfaces.oneLead', {
                        asOf: formatDateTime(found.as_of, language),
                        by: found.published_by,
                    })}
                />
            </div>

            <section className="card space-y-3 p-6">
                <div className="flex flex-wrap items-center gap-2">
                    <Tag tone="neutral">{found.model}</Tag>
                    {found.strike_convention !== '' && (
                        <Tag tone="accent">{found.strike_convention}</Tag>
                    )}
                    {found.delta_type !== '' && <Tag tone="neutral">{found.delta_type}</Tag>}
                    {found.stale && <Tag tone="warn">{t('marketdata.surfaces.stale')}</Tag>}
                    {found.superseded_at !== null && (
                        <Tag tone="muted">
                            {t('marketdata.surfaces.supersededAt', {
                                at: formatDateTime(found.superseded_at, language),
                            })}
                        </Tag>
                    )}
                </div>
                <dl className="grid gap-x-6 gap-y-1 text-sm sm:grid-cols-2">
                    <div className="flex justify-between gap-3">
                        <dt className="text-ink-faint">{t('marketdata.surfaces.asOf')}</dt>
                        <dd className="font-mono">{formatDateTime(found.as_of, language)}</dd>
                    </div>
                    <div className="flex justify-between gap-3">
                        <dt className="text-ink-faint">{t('marketdata.surfaces.publishedAt')}</dt>
                        <dd className="font-mono">
                            {found.published_at === null
                                ? ''
                                : formatDateTime(found.published_at, language)}
                        </dd>
                    </div>
                </dl>
            </section>

            <section className="card space-y-4 p-6">
                <header className="flex flex-wrap items-baseline justify-between gap-2">
                    <h2 className="text-lg font-medium">{t('marketdata.surfaces.grid')}</h2>
                    <span className="text-xs text-ink-faint">
                        {t('marketdata.surfaces.gridSummary', {
                            expiries: found.expiries.length,
                            strikes: found.strikes.length,
                        })}
                    </span>
                </header>
                {found.expiries.length === 0 || found.strikes.length === 0 ? (
                    <p className="text-sm text-ink-muted">{t('marketdata.surfaces.noGrid')}</p>
                ) : (
                    <div className="overflow-x-auto">
                        <table className="w-full text-sm">
                            <thead className="text-left text-xs text-ink-faint">
                                <tr>
                                    <th className="py-1 pr-4 font-normal">
                                        {t('marketdata.surfaces.expiry')}
                                    </th>
                                    {found.strikes.map((strike) => (
                                        <th
                                            key={strike}
                                            className="py-1 pr-4 font-mono font-normal"
                                        >
                                            {strike}
                                        </th>
                                    ))}
                                </tr>
                            </thead>
                            <tbody className="divide-y divide-line-subtle">
                                {found.expiries.map((expiry, row) => (
                                    <tr key={expiry}>
                                        <th className="py-2 pr-4 text-left font-mono font-normal">
                                            {expiry}
                                        </th>
                                        {(grid[row] ?? []).map((value, column) => (
                                            <td
                                                key={`${expiry}-${found.strikes[column] ?? ''}`}
                                                className="py-2 pr-4 font-mono"
                                            >
                                                {value === undefined ? (
                                                    <span
                                                        className="text-ink-faint"
                                                        title={t('marketdata.surfaces.hole')}
                                                    >
                                                        —
                                                    </span>
                                                ) : (
                                                    percent(value)
                                                )}
                                            </td>
                                        ))}
                                    </tr>
                                ))}
                            </tbody>
                        </table>
                    </div>
                )}
            </section>
        </div>
    );
}
