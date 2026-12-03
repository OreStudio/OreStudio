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
import { useState, type ReactNode } from 'react';
import { Link, useNavigate } from 'react-router';
import { readPublicationRuns } from '../api/dq.js';
import { useTranslation } from '../i18n/Provider.js';
import { publicationRunPath } from '../shell/paths.js';
import { AreaTrail } from '../shell/AreaTrail.js';
import { Notice, PageHeader, Tag } from '../ui/Primitives.js';
import { DEFAULT_PAGE_SIZE, Pager } from '../ui/Pager.js';
import { RefreshQueries } from '../ui/RefreshButton.js';
import { RelativeTime } from '../ui/Time.js';

/**
 * The history of publishing: what each run wrote, newest first.
 *
 * The log holds one row per dataset per publish and no run table, so this screen
 * is the log grouped by the instance that names each run. That is the question a
 * person brings to it — did the publish run, and what did it write — and it is the
 * one question the log cannot answer a dataset at a time.
 *
 * A run that failed is listed beside the runs that worked, because the steps
 * before the failure stay published: a history of the successes would report a
 * partial publish as no publish at all.
 */
export function DqPublicationsPage(): ReactNode {
    const { t } = useTranslation();
    const navigate = useNavigate();
    const [offset, setOffset] = useState(0);
    const [pageSize, setPageSize] = useState(DEFAULT_PAGE_SIZE);
    const runs = useQuery({
        queryKey: ['dq-runs', pageSize, offset],
        queryFn: () => readPublicationRuns(pageSize, offset),
    });

    const trail = <AreaTrail area="dq" screen={t('dq.publications.title')} />;
    const total = runs.data?.total ?? 0;

    return (
        <div className="space-y-4">
            <div>
                {trail}
                <PageHeader
                    title={t('dq.publications.title')}
                    description={t('dq.publications.lead')}
                    actions={<RefreshQueries keys={[['dq-runs', pageSize, offset]]} />}
                />
            </div>

            {runs.isError ? (
                <Notice tone="error">{runs.error.message}</Notice>
            ) : runs.data === undefined ? (
                <p className="text-sm text-ink-muted">{t('common.loading')}</p>
            ) : runs.data.runs.length === 0 ? (
                <Notice tone="info">{t('dq.publications.none')}</Notice>
            ) : (
                <section className="overflow-hidden rounded-md border border-line">
                    <div className="overflow-x-auto">
                        <table className="w-full text-left text-sm">
                            <thead>
                                <tr className="border-b border-line text-xs text-ink-muted">
                                    <th className="px-4 py-2 font-medium">
                                        {t('dq.publications.when')}
                                    </th>
                                    <th className="px-4 py-2 font-medium">
                                        {t('dq.publications.by')}
                                    </th>
                                    <th className="px-4 py-2 font-medium">
                                        {t('dq.publications.mode')}
                                    </th>
                                    <th className="px-4 py-2 text-right font-medium">
                                        {t('dq.publications.datasets')}
                                    </th>
                                    <th className="px-4 py-2 text-right font-medium">
                                        {t('dq.receipt.inserted')}
                                    </th>
                                    <th className="px-4 py-2 text-right font-medium">
                                        {t('dq.receipt.updated')}
                                    </th>
                                    <th className="px-4 py-2 text-right font-medium">
                                        {t('dq.receipt.skipped')}
                                    </th>
                                    <th className="px-4 py-2 text-right font-medium">
                                        {t('dq.receipt.deleted')}
                                    </th>
                                    <th className="px-4 py-2 font-medium">
                                        {t('dq.publications.result')}
                                    </th>
                                    <th className="px-4 py-2 font-medium">
                                        {t('dq.publications.run')}
                                    </th>
                                </tr>
                            </thead>
                            <tbody>
                                {runs.data.runs.map((run) => {
                                    const to = publicationRunPath(run.instance_id);
                                    return (
                                        <tr
                                            key={run.instance_id}
                                            tabIndex={0}
                                            className="cursor-pointer border-b border-line-subtle last:border-b-0 hover:bg-surface-hover"
                                            onClick={() => navigate(to)}
                                            onKeyDown={(event) => {
                                                if (event.key === 'Enter' || event.key === ' ') {
                                                    navigate(to);
                                                }
                                            }}
                                        >
                                            <td className="px-4 py-2 font-mono text-xs">
                                                <RelativeTime at={run.published_at} />
                                            </td>
                                            <td className="px-4 py-2 font-mono text-xs">
                                                {run.published_by}
                                            </td>
                                            <td className="px-4 py-2 font-mono text-xs">
                                                {run.mode}
                                            </td>
                                            <td className="px-4 py-2 text-right font-mono text-xs">
                                                {run.dataset_count.toLocaleString()}
                                            </td>
                                            <td className="px-4 py-2 text-right font-mono text-xs">
                                                {run.records_inserted.toLocaleString()}
                                            </td>
                                            <td className="px-4 py-2 text-right font-mono text-xs">
                                                {run.records_updated.toLocaleString()}
                                            </td>
                                            <td className="px-4 py-2 text-right font-mono text-xs">
                                                {run.records_skipped.toLocaleString()}
                                            </td>
                                            <td className="px-4 py-2 text-right font-mono text-xs">
                                                {run.records_deleted.toLocaleString()}
                                            </td>
                                            <td className="px-4 py-2 text-xs">
                                                {run.failed_count > 0 ? (
                                                    <Tag tone="down">
                                                        {t('dq.publications.failed', {
                                                            count: String(run.failed_count),
                                                        })}
                                                    </Tag>
                                                ) : (
                                                    <Tag>{t('dq.publications.clean')}</Tag>
                                                )}
                                            </td>
                                            <td className="px-4 py-2 text-xs">
                                                <Link
                                                    className="text-accent hover:text-accent-bright"
                                                    to={to}
                                                >
                                                    {t('dq.publications.open')}
                                                </Link>
                                            </td>
                                        </tr>
                                    );
                                })}
                            </tbody>
                        </table>
                    </div>
                    <Pager
                        offset={offset}
                        shown={runs.data.runs.length}
                        total={total}
                        pageSize={pageSize}
                        showing={t('dq.publications.showing', {
                            shown: String(runs.data.runs.length),
                            total: String(total),
                        })}
                        onMove={setOffset}
                        onPageSize={(size) => {
                            setPageSize(size);
                            setOffset(0);
                        }}
                    />
                </section>
            )}

            <Notice tone="info">{t('dq.publications.gap')}</Notice>
        </div>
    );
}
