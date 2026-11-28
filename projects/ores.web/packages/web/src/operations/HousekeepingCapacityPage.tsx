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

/**
 * The disk over time: the database's size and the free space, as lines.
 *
 * Two charts and not one. The two figures are written in the same unit and are
 * two orders of magnitude apart, so a shared scale would draw the database as a
 * flat line at the foot and say nothing; each chart states its own scale, and the
 * two share the window so a step in one lines up with the step in the other.
 *
 * A chart's axis is the window the read covered, never the browser's clock: a
 * screen that subtracted its own hours would put the axis in a place the
 * installation never measured.
 */

import { useQuery } from '@tanstack/react-query';
import { useState, type ReactNode } from 'react';
import { STORE_RANGES, type StoreRange } from '@ores/wire-protocol/browser';
import { api } from '../api/client.js';
import { useTranslation } from '../i18n/Provider.js';
import { AreaTrail } from '../shell/AreaTrail.js';
import { PATHS } from '../shell/paths.js';
import { ScreenFrame } from '../shell/ScreenFrame.js';
import { Metric } from '../ui/Metric.js';
import { PresetBar } from '../ui/Presets.js';
import { Notice } from '../ui/Primitives.js';
import { TimeChart } from '../ui/TimeChart.js';
import { changeOf, daysOfSpaceLeft, latestOf, verdictOf } from './capacity.js';
import { RANGE_WORD, formatSize } from './housekeeping.js';

const RANGES = STORE_RANGES;

export function HousekeepingCapacityPage(): ReactNode {
    const { t } = useTranslation();
    const [range, setRange] = useState<StoreRange>('24h');
    const capacity = useQuery({
        queryKey: ['operations', 'housekeeping', 'capacity', range],
        queryFn: () => api.housekeepingCapacity(range),
    });

    const trail = (
        <AreaTrail
            area="operations"
            steps={[
                { label: t('operations.screens.housekeeping'), to: PATHS.housekeeping },
                { label: t('operations.capacity.title') },
            ]}
        />
    );

    if (capacity.isPending || capacity.isError) {
        return (
            <ScreenFrame
                trail={trail}
                title={t('operations.capacity.title')}
                description={t('operations.capacity.description')}
            >
                {capacity.isError ? (
                    <Notice tone="error">{capacity.error.message}</Notice>
                ) : (
                    <p className="text-sm text-ink-muted">{t('common.loading')}</p>
                )}
            </ScreenFrame>
        );
    }

    const view = capacity.data;
    const latest = latestOf(view.samples);
    const change = changeOf(view.samples);
    const days = daysOfSpaceLeft(view.samples);
    const verdict = verdictOf(view.samples);

    return (
        <ScreenFrame
            trail={trail}
            title={t('operations.capacity.title')}
            description={t('operations.capacity.description')}
        >
            <section className="card flex flex-wrap items-start justify-between gap-3 p-4">
                <div className="grid flex-1 gap-4 sm:grid-cols-2 lg:grid-cols-4">
                    <Metric
                        label={t('operations.capacity.figures.database')}
                        value={latest === null ? '—' : formatSize(latest.database_bytes)}
                        {...(change.database === null
                            ? {}
                            : {
                                  note: t('operations.capacity.change', {
                                      share: (change.database * 100).toFixed(1),
                                  }),
                              })}
                    />
                    <Metric
                        label={t('operations.capacity.figures.free')}
                        value={
                            latest?.disk_free_bytes == null
                                ? t('operations.capacity.unknown')
                                : formatSize(latest.disk_free_bytes)
                        }
                        tone={verdict === 'alarm' ? 'bad' : verdict === 'warn' ? 'warn' : 'neutral'}
                        {...(change.free === null
                            ? {}
                            : {
                                  note: t('operations.capacity.change', {
                                      share: (change.free * 100).toFixed(1),
                                  }),
                              })}
                    />
                    <Metric
                        label={t('operations.capacity.figures.partition')}
                        value={
                            latest?.disk_total_bytes == null
                                ? t('operations.capacity.unknown')
                                : formatSize(latest.disk_total_bytes)
                        }
                    />
                    <Metric
                        label={t('operations.capacity.figures.lasts')}
                        value={
                            days === null
                                ? t('operations.capacity.notMeasurable')
                                : t('operations.capacity.days', {
                                      days: days >= 1000 ? '1000+' : String(Math.round(days)),
                                  })
                        }
                        tone={days !== null && days < 30 ? 'bad' : 'neutral'}
                    />
                </div>
                <PresetBar
                    label={t('operations.capacity.rangeLabel')}
                    presets={RANGES}
                    value={range}
                    labelOf={(preset) =>
                        t(`operations.housekeeping.size.ranges.${RANGE_WORD[preset]}`)
                    }
                    onChange={setRange}
                />
            </section>

            {latest === null ? (
                <Notice tone="warn">{t('operations.capacity.noSample')}</Notice>
            ) : (
                <>
                    <section className="card space-y-3 p-4">
                        <header className="space-y-1">
                            <h2 className="text-sm font-medium">
                                {t('operations.capacity.database.title')}
                            </h2>
                            <p className="text-xs text-ink-faint">
                                {t('operations.capacity.database.lead')}
                            </p>
                        </header>
                        {view.from_at !== null && view.to_at !== null && view.samples.length > 1 ? (
                            <TimeChart
                                window={{ from: view.from_at, to: view.to_at }}
                                points={view.samples.map((sample) => ({
                                    at: sample.sampled_at,
                                    value: sample.database_bytes,
                                }))}
                                format={formatSize}
                                caption={t('operations.capacity.database.caption')}
                            />
                        ) : (
                            <p className="text-sm text-ink-muted">
                                {t('operations.capacity.onePoint')}
                            </p>
                        )}
                    </section>

                    <section className="card space-y-3 p-4">
                        <header className="space-y-1">
                            <h2 className="text-sm font-medium">
                                {t('operations.capacity.free.title')}
                            </h2>
                            <p className="text-xs text-ink-faint">
                                {t('operations.capacity.free.lead')}
                            </p>
                        </header>
                        {view.from_at !== null && view.to_at !== null && view.samples.length > 1 ? (
                            <TimeChart
                                window={{ from: view.from_at, to: view.to_at }}
                                points={view.samples
                                    .filter(
                                        (
                                            sample,
                                        ): sample is typeof sample & {
                                            readonly disk_free_bytes: number;
                                        } => sample.disk_free_bytes !== null,
                                    )
                                    .map((sample) => ({
                                        at: sample.sampled_at,
                                        value: sample.disk_free_bytes,
                                    }))}
                                format={formatSize}
                                caption={t('operations.capacity.free.caption')}
                            />
                        ) : (
                            <p className="text-sm text-ink-muted">
                                {t('operations.capacity.onePoint')}
                            </p>
                        )}
                    </section>

                    <p className="text-xs text-ink-faint">
                        {t('operations.capacity.footnote', {
                            host: latest.host_name,
                            path: latest.measured_path,
                        })}
                    </p>
                </>
            )}
        </ScreenFrame>
    );
}
