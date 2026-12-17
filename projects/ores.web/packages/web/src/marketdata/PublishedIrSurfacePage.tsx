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
import { useState, type ReactNode } from 'react';
import { Link, useParams } from 'react-router';
import { wireMillis } from '@ores/wire-protocol/browser';
import { api, type PublishedIrSurfaceGrid } from '../api/client.js';
import { useTranslation } from '../i18n/Provider.js';
import { AreaTrail } from '../shell/AreaTrail.js';
import { surfaceResolutionPath } from '../shell/paths.js';
import { Notice, PageHeader, Tag } from '../ui/Primitives.js';
import { useTabs } from '../ui/Tabs.js';
import { formatDateTime } from '../ui/Time.js';
import {
    BUILDING_TAB,
    BuildingTab,
    DASHBOARD_TAB,
    DashboardTab,
    MADE_FROM_TAB,
    MadeFromTab,
    SHAPE_TAB,
    objectTabTitle,
    useProducedObject,
} from './objectTabs.js';
import { CubeReading, LadderReading, SkewReading, SurfaceReading } from './IrReadings.js';
import { cubeOf } from './irSurfacePlot.js';
import { marksOf } from './cellMarks.js';
import { MethodNote } from './MethodNote.js';

/**
 * One published interest rate surface, read four ways.
 *
 * A swaption quotes an expiry, an underlying term and a strike level, so the
 * volatility is a fourth number and no single picture holds all four. Each reading
 * fixes one axis and answers a different question: the ladder the numbers, the skew
 * the slope, the surface the shape, the cube the level axis. All four ship, because
 * a person changes question without changing screen.
 *
 * The page has the tabs of every produced object. The four readings are its
 * Shape tab, and the facts of the set are its Details.
 */

const READING_KEY = {
    ladder: 'marketdata.irSurfaces.readings.ladder',
    skew: 'marketdata.irSurfaces.readings.skew',
    surface: 'marketdata.irSurfaces.readings.surface',
    cube: 'marketdata.irSurfaces.readings.cube',
} as const;

type Reading = keyof typeof READING_KEY;

const READINGS: readonly Reading[] = ['ladder', 'skew', 'surface', 'cube'];

/** The tabs of every produced object, with the facts of the set last. */
const TABS = [DASHBOARD_TAB, SHAPE_TAB, BUILDING_TAB, MADE_FROM_TAB, 'details'] as const;

export function PublishedIrSurfacePage(): ReactNode {
    const { t, has, language } = useTranslation();
    const { blueprintId = '', asOf = '' } = useParams();
    const surface = useQuery({
        queryKey: ['published-ir-surface', blueprintId, asOf],
        queryFn: () => api.publishedIrSurface({ blueprintId, asOf: decodeURIComponent(asOf) }),
        enabled: blueprintId !== '' && asOf !== '',
    });
    const { tab, bar } = useTabs({
        label: t('marketdata.health.tabs'),
        tabs: [...TABS],
        titleOf: (candidate) => objectTabTitle(t, has, candidate) ?? candidate,
    });
    // The read of one surface states no set id, so the set is told by its as-of.
    const drawnAt = surface.data === undefined ? Number.NaN : wireMillis(surface.data.as_of);
    const object = useProducedObject(
        'ir_vol_surface',
        surface.data?.blueprint_name ?? '',
        (one) => one.subjectId === blueprintId && wireMillis(one.asOf) === drawnAt,
    );
    const [reading, setReading] = useState<Reading>('ladder');
    const [level, setLevel] = useState<number | undefined>(undefined);

    if (surface.isPending) {
        return <p className="text-sm text-ink-muted">{t('common.loading')}</p>;
    }
    if (surface.isError) {
        return <Notice tone="error">{surface.error.message}</Notice>;
    }
    const found: PublishedIrSurfaceGrid = surface.data;
    const cube = cubeOf(found);
    const picked =
        level === undefined
            ? Math.max(
                  0,
                  cube.levels.findIndex((label) => label === 'ATM'),
              )
            : Math.min(level, Math.max(0, cube.levels.length - 1));
    return (
        <div className="space-y-6">
            <div>
                <AreaTrail
                    area="marketdata"
                    screen={t('marketdata.irSurfaces.one')}
                    steps={[
                        {
                            label: t('marketdata.irSurfaces.title'),
                            to: '/market-data/published-ir-surfaces',
                        },
                    ]}
                />
                <PageHeader
                    title={found.blueprint_name}
                    description={t('marketdata.irSurfaces.oneLead', {
                        asOf: formatDateTime(found.as_of, language),
                        by: found.published_by,
                    })}
                />
                <div className="mb-4 flex flex-wrap items-center gap-2">
                    <Tag tone="neutral">{found.model}</Tag>
                    <Link
                        to={surfaceResolutionPath(blueprintId)}
                        className="ml-auto text-sm text-accent hover:underline"
                    >
                        {t('marketdata.surfaceResolution.open')}
                    </Link>
                    {found.superseded_at !== null && (
                        <Tag tone="muted">
                            {t('marketdata.surfaces.supersededAt', {
                                at: formatDateTime(found.superseded_at, language),
                            })}
                        </Tag>
                    )}
                </div>
                {bar}
            </div>

            {tab === DASHBOARD_TAB && <DashboardTab found={object} />}
            {tab === BUILDING_TAB && <BuildingTab found={object} />}
            {tab === MADE_FROM_TAB && <MadeFromTab found={object} />}
            {/* A surface set stamps its blueprint's version, which the kind's note at 0 explains. */}
            {tab === 'details' && <MethodNote kind="IR_VOL_SURFACE_CALIBRATION" version={0} />}
            {tab === 'details' && (
                <section className="card space-y-3 p-6">
                    <dl className="grid gap-x-6 gap-y-1 text-sm sm:grid-cols-2">
                        <div className="flex justify-between gap-3">
                            <dt className="text-ink-faint">{t('marketdata.surfaces.asOf')}</dt>
                            <dd className="font-mono">{formatDateTime(found.as_of, language)}</dd>
                        </div>
                        <div className="flex justify-between gap-3">
                            <dt className="text-ink-faint">
                                {t('marketdata.surfaces.publishedAt')}
                            </dt>
                            <dd className="font-mono">
                                {found.published_at === null
                                    ? ''
                                    : formatDateTime(found.published_at, language)}
                            </dd>
                        </div>
                    </dl>
                    <div className="flex flex-wrap gap-4 text-xs text-ink-faint">
                        <span>
                            {t('marketdata.irSurfaces.fitSummary', {
                                expiries: cube.expiries.length,
                                terms: cube.terms.length,
                                levels: cube.levels.length,
                            })}
                        </span>
                        <span className="font-mono">{found.series_id}</span>
                    </div>
                </section>
            )}

            {tab === SHAPE_TAB && (
                <section className="card space-y-4 p-6">
                    <header className="flex flex-wrap items-center justify-between gap-3">
                        <h2 className="text-lg font-medium">{t('marketdata.surfaces.grid')}</h2>
                        <div className="flex flex-wrap items-center gap-2">
                            <span className="text-xs text-ink-faint">
                                {t('marketdata.irSurfaces.level')}
                            </span>
                            {cube.levels.map((label, index) => (
                                <button
                                    key={label}
                                    type="button"
                                    aria-pressed={index === picked}
                                    onClick={() => setLevel(index)}
                                    className={
                                        index === picked
                                            ? 'rounded border border-accent px-2 py-1 text-sm'
                                            : 'rounded border border-line px-2 py-1 text-sm text-ink-muted hover:text-ink'
                                    }
                                >
                                    {label}
                                </button>
                            ))}
                            <span className="mx-2 h-4 w-px bg-line" />
                            {READINGS.map((option) => (
                                <button
                                    key={option}
                                    type="button"
                                    aria-pressed={option === reading}
                                    onClick={() => setReading(option)}
                                    className={
                                        option === reading
                                            ? 'rounded border border-accent px-2 py-1 text-sm'
                                            : 'rounded border border-line px-2 py-1 text-sm text-ink-muted hover:text-ink'
                                    }
                                >
                                    {t(READING_KEY[option])}
                                </button>
                            ))}
                        </div>
                    </header>
                    {cube.expiries.length === 0 ||
                    cube.terms.length === 0 ||
                    cube.levels.length === 0 ? (
                        <p className="text-sm text-ink-muted">
                            {t('marketdata.irSurfaces.noGrid')}
                        </p>
                    ) : reading === 'ladder' ? (
                        <LadderReading cube={cube} level={picked} marks={marksOf(object.object)} />
                    ) : reading === 'skew' ? (
                        <SkewReading cube={cube} level={picked} />
                    ) : reading === 'surface' ? (
                        <SurfaceReading cube={cube} level={picked} />
                    ) : (
                        <CubeReading cube={cube} level={picked} />
                    )}
                </section>
            )}
        </div>
    );
}
