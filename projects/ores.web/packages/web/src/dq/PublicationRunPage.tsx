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
 */

import { useQuery } from '@tanstack/react-query';
import type { ReactNode } from 'react';
import { useNavigate, useParams } from 'react-router';
import { readPublicationRuns, readRunPublications } from '../api/dq.js';
import { RunReceipt } from './RunReceipt.js';
import { useTranslation } from '../i18n/Provider.js';
import { PATHS } from '../shell/paths.js';
import { AreaTrail } from '../shell/AreaTrail.js';
import { Button, Fact, Notice, PageHeader, Tag } from '../ui/Primitives.js';
import { RefreshQueries } from '../ui/RefreshButton.js';
import { RelativeTime } from '../ui/Time.js';

/**
 * One run, with what each of its datasets wrote.
 *
 * The run is read from the grouped log, so the screen states the same totals the
 * list does, and its rows are the log read by instance. Nothing here is derived
 * from the other: a run's totals are what its rows say, summed by the store.
 *
 * This is the address a dataset's publication row opens, and the one the rail
 * links to at the end of a publish, so a run has one page wherever it is met.
 */
export function PublicationRunPage(): ReactNode {
    const { t } = useTranslation();
    const { instance = '' } = useParams<{ instance: string }>();
    const navigate = useNavigate();
    // The run is read by its instance and not searched for in a page of runs: a
    // page of the newest fifty answers nothing at all for an older run.
    const runs = useQuery({
        queryKey: ['dq-run-of', instance],
        queryFn: () => readPublicationRuns(1, 0, instance),
        enabled: instance !== '',
    });
    const rows = useQuery({
        queryKey: ['dq-receipt', instance],
        queryFn: () => readRunPublications(instance),
        enabled: instance !== '',
    });

    const run = runs.data?.runs.find((one) => one.instance_id === instance);
    const trail = <AreaTrail area="dq" screen={t('dq.publications.title')} />;

    return (
        <div className="space-y-4">
            <div>
                {trail}
                <PageHeader
                    title={t('dq.run.title')}
                    description={t('dq.run.lead')}
                    actions={
                        <span className="flex items-center gap-2">
                            <RefreshQueries keys={[['dq-receipt', instance]]} />
                            <Button
                                size="sm"
                                variant="ghost"
                                onClick={() => navigate(PATHS.dataQualityPublications)}
                            >
                                {t('dq.run.back')}
                            </Button>
                        </span>
                    }
                />
            </div>

            {instance === '' ? (
                <Notice tone="info">{t('dq.run.missing')}</Notice>
            ) : runs.isError ? (
                <Notice tone="error">{runs.error.message}</Notice>
            ) : (
                <section className="overflow-hidden rounded-md border border-line">
                    <div className="space-y-4 px-4 py-4">
                        {run === undefined ? (
                            <Notice tone="info">{t('dq.run.missing')}</Notice>
                        ) : (
                            <div className="grid gap-x-8 gap-y-1 text-sm sm:grid-cols-2">
                                <Fact label={t('dq.run.instance')}>
                                    <span className="font-mono text-xs">{run.instance_id}</span>
                                </Fact>
                                <Fact label={t('dq.run.when')}>
                                    <RelativeTime at={run.published_at} />
                                </Fact>
                                <Fact label={t('dq.run.by')}>{run.published_by}</Fact>
                                <Fact label={t('dq.run.mode')}>{run.mode}</Fact>
                                <Fact label={t('dq.run.datasets')}>
                                    {t('dq.run.counts', {
                                        count: String(run.dataset_count),
                                        inserted: String(run.records_inserted),
                                        updated: String(run.records_updated),
                                        skipped: String(run.records_skipped),
                                        deleted: String(run.records_deleted),
                                    })}
                                </Fact>
                                <Fact label={t('dq.run.result')}>
                                    <Tag tone={run.failed_count > 0 ? 'down' : 'up'}>
                                        {run.failed_count > 0
                                            ? t('dq.publications.failed', {
                                                  count: String(run.failed_count),
                                              })
                                            : t('dq.publications.clean')}
                                    </Tag>
                                </Fact>
                            </div>
                        )}

                        {run !== undefined && run.failed_count > 0 ? (
                            <Notice tone="error">{t('dq.run.halted')}</Notice>
                        ) : null}

                        <h2 className="text-sm font-medium">{t('dq.receipt.title')}</h2>
                        <p className="text-sm text-ink-muted">{t('dq.receipt.lead')}</p>
                        <RunReceipt
                            rows={rows.data ?? []}
                            failure={rows.isError ? rows.error.message : ''}
                            loading={rows.isPending}
                        />
                    </div>
                </section>
            )}
        </div>
    );
}
