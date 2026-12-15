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

import { useMutation, useQuery, useQueryClient } from '@tanstack/react-query';
import { useState, type ReactNode } from 'react';
import { useParams } from 'react-router';
import { api, type PublishedSurfaceGrid } from '../api/client.js';
import { useTranslation } from '../i18n/Provider.js';
import { AreaTrail } from '../shell/AreaTrail.js';
import { Button, Notice, PageHeader, Tag } from '../ui/Primitives.js';
import { useTabs } from '../ui/Tabs.js';
import { formatDateTime } from '../ui/Time.js';
import { CellSign, marksOf, marksOfRow } from './cellMarks.js';
import { SurfaceReading } from './IrReadings.js';
import { cubeOfGrid, type IrCube } from './irSurfacePlot.js';
import { SmileChart } from './SmileChart.js';
import { MethodNote } from './MethodNote.js';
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

/**
 * One published volatility surface, exactly as it was published.
 *
 * The read answers the newest set of the blueprint at or before the as-of, with
 * the grid it was fitted on and the convention its strikes are read under. A
 * cell the calibration left empty is drawn empty and never as a zero, because a
 * volatility nobody fitted and a volatility of nought are different facts.
 *
 * The page has the tabs of every produced object. The grid is its Shape tab, and
 * the facts of the set, with the act that takes it out of use, are its Details.
 */

/** The cells of the grid, an expiry's vols in the blueprint's strike order. */
export function gridOf(
    surface: PublishedSurfaceGrid,
): readonly (readonly (number | undefined)[])[] {
    return surface.grid.expiries.map((expiry) =>
        surface.grid.strikes.map((strike) => {
            const found = surface.grid.points.find(
                (point) => point.expiry === expiry && point.strike === strike,
            );
            return found === undefined ? undefined : found.volatility;
        }),
    );
}

/**
 * The surface as a picture a reader turns, and its smiles on one scale. A plane
 * needs two expiries and two strikes, so a narrower grid draws its smiles alone.
 */
function SurfacePictures({ cube }: { readonly cube: IrCube }): ReactNode {
    const { t } = useTranslation();
    return (
        <div className="space-y-6">
            {cube.expiries.length > 1 && cube.terms.length > 1 && (
                <SurfaceReading
                    cube={cube}
                    level={0}
                    lead={t('marketdata.surfaces.surfacePicture')}
                    label={t('marketdata.surfaces.surfacePicture')}
                />
            )}
            <div className="space-y-2">
                <p className="text-sm text-ink-muted">{t('marketdata.surfaces.smiles')}</p>
                <SmileChart sets={[{ cube }]} label={t('marketdata.surfaces.smiles')} />
            </div>
        </div>
    );
}

/** A volatility as a person reads it: a percentage, at four places. */
function percent(value: number): string {
    return `${(value * 100).toFixed(4)}%`;
}

/**
 * The act that takes the set out of use, in the words the record keeps.
 *
 * The reason is required and the comment is not: a withdrawal that said nothing
 * would leave the next reader to guess whether the set was wrong, stale or
 * replaced. The control is drawn only for a set in use, because a set that left
 * use has nothing left to end.
 */
function WithdrawPanel({ publishId }: { readonly publishId: string }): ReactNode {
    const { t } = useTranslation();
    const [reason, setReason] = useState('');
    const [comment, setComment] = useState('');
    const queries = useQueryClient();
    const withdraw = useMutation({
        mutationFn: () =>
            api.withdrawPublishedSet({
                kind: 'surface',
                publishId,
                reasonCode: reason.trim(),
                comment: comment.trim(),
            }),
        onSuccess: async () => {
            await queries.invalidateQueries({ queryKey: ['published-surface'] });
            await queries.invalidateQueries({ queryKey: ['published-surfaces'] });
            setReason('');
            setComment('');
        },
    });

    return (
        <section className="rounded-md border border-warn/40 bg-warn/5 p-4">
            <h2 className="mb-1 text-xs font-semibold tracking-wide uppercase">
                {t('marketdata.surfaces.withdraw.title')}
            </h2>
            <p className="mb-3 text-sm text-ink-muted">{t('marketdata.surfaces.withdraw.lead')}</p>
            {withdraw.isError && <Notice tone="error">{withdraw.error.message}</Notice>}
            <div className="grid gap-3 sm:grid-cols-2">
                <label className="flex flex-col gap-1 text-sm">
                    <span className="text-ink-faint">
                        {t('marketdata.surfaces.withdraw.reason')}
                    </span>
                    <input
                        className="rounded-md border border-line bg-surface px-2 py-1"
                        value={reason}
                        maxLength={100}
                        onChange={(event) => setReason(event.target.value)}
                        placeholder={t('marketdata.surfaces.withdraw.reasonPlaceholder')}
                    />
                </label>
                <label className="flex flex-col gap-1 text-sm">
                    <span className="text-ink-faint">
                        {t('marketdata.surfaces.withdraw.comment')}
                    </span>
                    <input
                        className="rounded-md border border-line bg-surface px-2 py-1"
                        value={comment}
                        maxLength={500}
                        onChange={(event) => setComment(event.target.value)}
                        placeholder={t('marketdata.surfaces.withdraw.commentPlaceholder')}
                    />
                </label>
            </div>
            <div className="mt-3 flex flex-wrap items-center gap-3">
                <Button
                    variant="danger"
                    pending={withdraw.isPending}
                    pendingLabel={t('marketdata.surfaces.withdraw.working')}
                    disabled={reason.trim() === ''}
                    onClick={() => withdraw.mutate()}
                >
                    {t('marketdata.surfaces.withdraw.submit')}
                </Button>
                {reason.trim() === '' && (
                    <span className="text-xs text-ink-faint">
                        {t('marketdata.surfaces.withdraw.reasonRequired')}
                    </span>
                )}
            </div>
        </section>
    );
}

/** The tabs of every produced object, with the facts of the set last. */
const TABS = [DASHBOARD_TAB, SHAPE_TAB, BUILDING_TAB, MADE_FROM_TAB, 'details'] as const;

export function PublishedSurfacePage(): ReactNode {
    const { t, has, language } = useTranslation();
    const { blueprintId = '', asOf = '' } = useParams();
    const surface = useQuery({
        queryKey: ['published-surface', blueprintId, asOf],
        queryFn: () => api.publishedSurface({ blueprintId, asOf: decodeURIComponent(asOf) }),
        enabled: blueprintId !== '' && asOf !== '',
    });
    const { tab, bar } = useTabs({
        label: t('marketdata.health.tabs'),
        tabs: [...TABS],
        titleOf: (candidate) => objectTabTitle(t, has, candidate) ?? candidate,
    });
    const object = useProducedObject(
        'fx_vol_surface',
        surface.data?.blueprint_name ?? '',
        (one) => one.publishId === surface.data?.state.publish_id,
    );

    if (surface.isPending) {
        return <p className="text-sm text-ink-muted">{t('common.loading')}</p>;
    }
    if (surface.isError) {
        return <Notice tone="error">{surface.error.message}</Notice>;
    }
    const found = surface.data;
    const grid = gridOf(found);
    const marks = marksOf(object.object);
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
                <div className="mb-4 flex flex-wrap items-center gap-2">
                    <Tag tone="neutral">{found.model}</Tag>
                    {found.strike_convention !== '' && (
                        <Tag tone="accent">{found.strike_convention}</Tag>
                    )}
                    {found.delta_type !== '' && <Tag tone="neutral">{found.delta_type}</Tag>}
                    {found.stale && <Tag tone="warn">{t('marketdata.surfaces.stale')}</Tag>}
                    {found.state.state_code === 'withdrawn' && (
                        <Tag tone="muted">{t('marketdata.surfaces.state.withdrawn')}</Tag>
                    )}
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
            {tab === 'details' && <MethodNote kind="FX_VOL_SURFACE_CALIBRATION" version={0} />}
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
                        {found.state.ended_at !== null && (
                            <div className="flex justify-between gap-3">
                                <dt className="text-ink-faint">
                                    {t('marketdata.surfaces.endedAt')}
                                </dt>
                                <dd className="font-mono">
                                    {formatDateTime(found.state.ended_at, language)}
                                </dd>
                            </div>
                        )}
                        {found.state.ended_by !== '' && (
                            <div className="flex justify-between gap-3">
                                <dt className="text-ink-faint">
                                    {t('marketdata.surfaces.endedBy')}
                                </dt>
                                <dd className="font-mono">{found.state.ended_by}</dd>
                            </div>
                        )}
                    </dl>
                </section>
            )}

            {tab === 'details' &&
                found.state.state_code === 'published' &&
                found.state.publish_id !== '' && (
                    <WithdrawPanel publishId={found.state.publish_id} />
                )}

            {tab === SHAPE_TAB && (
                <section className="card space-y-4 p-6">
                    <header className="flex flex-wrap items-baseline justify-between gap-2">
                        <h2 className="text-lg font-medium">{t('marketdata.surfaces.grid')}</h2>
                        <span className="text-xs text-ink-faint">
                            {t('marketdata.surfaces.gridSummary', {
                                expiries: found.grid.expiries.length,
                                strikes: found.grid.strikes.length,
                            })}
                        </span>
                    </header>
                    {found.grid.expiries.length === 0 || found.grid.strikes.length === 0 ? (
                        <p className="text-sm text-ink-muted">{t('marketdata.surfaces.noGrid')}</p>
                    ) : (
                        <SurfacePictures
                            cube={cubeOfGrid(found.grid.expiries, found.grid.strikes, grid)}
                        />
                    )}
                    {found.grid.expiries.length > 0 && found.grid.strikes.length > 0 && (
                        <div className="overflow-x-auto">
                            <table className="w-full text-sm">
                                <thead className="text-left text-xs text-ink-faint">
                                    <tr>
                                        <th className="py-1 pr-4 font-normal">
                                            {t('marketdata.surfaces.expiry')}
                                        </th>
                                        {found.grid.strikes.map((strike) => (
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
                                    {found.grid.expiries.map((expiry, row) => (
                                        <tr key={expiry}>
                                            <th className="py-2 pr-4 text-left font-mono font-normal">
                                                {expiry}
                                                <CellSign marks={marksOfRow(marks, expiry)} />
                                            </th>
                                            {(grid[row] ?? []).map((value, column) => (
                                                <td
                                                    key={`${expiry}-${found.grid.strikes[column] ?? ''}`}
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
            )}
        </div>
    );
}
