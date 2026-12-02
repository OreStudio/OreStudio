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

import type { ReactNode } from 'react';
import { Link } from 'react-router';
import type { DatasetPublication } from '@ores/wire-protocol/generated/dq/protocol/dataset_publications_protocol';
import { RelativeTime } from '../ui/Time.js';
import { messagesOf } from './messages.js';
import { outcomeLabel, outcomeTone } from './outcome.js';
import { useTranslation } from '../i18n/Provider.js';
import { datasetPath } from '../shell/paths.js';
import { Notice, Tag } from '../ui/Primitives.js';

/**
 * What one run wrote, dataset by dataset.
 *
 * This is the log read by instance, and it is drawn in two places: on the run's
 * own page, and as the last step of the rail that started it. One component for
 * both, because a receipt that said one thing at the end of a run and another on
 * the run's page is the screen contradicting itself.
 *
 * The counts are what the step wrote, and the dataset is a link: the receipt
 * answers what a run did, and each of its rows answers what became of one dataset.
 * A run whose steps wrote nothing says so rather than drawing an empty table.
 */
export function RunReceipt({
    rows,
    failure,
    loading,
}: {
    readonly rows: readonly DatasetPublication[];
    readonly failure: string;
    readonly loading: boolean;
}): ReactNode {
    const { t } = useTranslation();

    if (failure !== '') {
        return <Notice tone="error">{failure}</Notice>;
    }
    if (rows.length === 0) {
        return <Notice tone="info">{loading ? t('common.loading') : t('dq.receipt.none')}</Notice>;
    }

    return (
        <>
            <table className="w-full text-left text-sm">
                <thead>
                    <tr className="border-b border-line text-xs text-ink-muted">
                        <th className="px-3 py-2 font-medium">{t('dq.receipt.dataset')}</th>
                        <th className="px-3 py-2 text-right font-medium">
                            {t('dq.receipt.inserted')}
                        </th>
                        <th className="px-3 py-2 text-right font-medium">
                            {t('dq.receipt.updated')}
                        </th>
                        <th className="px-3 py-2 text-right font-medium">
                            {t('dq.receipt.skipped')}
                        </th>
                        <th className="px-3 py-2 text-right font-medium">
                            {t('dq.receipt.deleted')}
                        </th>
                        <th className="px-3 py-2 font-medium">{t('dq.receipt.outcome')}</th>
                        <th className="px-3 py-2 font-medium">{t('dq.receipt.when')}</th>
                    </tr>
                </thead>
                <tbody>
                    {rows.map((row) => (
                        <tr
                            key={row.dataset_code}
                            className="border-b border-line-subtle last:border-b-0"
                        >
                            <td className="px-3 py-1.5">
                                <Link
                                    className="block font-mono text-xs text-accent hover:text-accent-bright"
                                    to={datasetPath(row.dataset_code)}
                                >
                                    {row.dataset_code}
                                </Link>
                                <span className="block text-[11px] text-ink-faint">
                                    {row.target_table}
                                </span>
                                {messagesOf(row).map((one) => (
                                    <span key={one} className="block text-[11px] text-ink-faint">
                                        {one}
                                    </span>
                                ))}
                            </td>
                            <td className="px-3 py-1.5 text-right font-mono text-xs">
                                {row.records_inserted.toLocaleString()}
                            </td>
                            <td className="px-3 py-1.5 text-right font-mono text-xs">
                                {row.records_updated.toLocaleString()}
                            </td>
                            <td className="px-3 py-1.5 text-right font-mono text-xs">
                                {row.records_skipped.toLocaleString()}
                            </td>
                            <td className="px-3 py-1.5 text-right font-mono text-xs">
                                {row.records_deleted.toLocaleString()}
                            </td>
                            <td className="px-3 py-1.5 text-xs">
                                <Tag tone={outcomeTone(row.outcome)}>
                                    {outcomeLabel(t, row.outcome)}
                                </Tag>
                            </td>
                            <td className="px-3 py-1.5 text-xs text-ink-faint">
                                <RelativeTime at={row.published_at} />
                            </td>
                        </tr>
                    ))}
                </tbody>
            </table>
            <p className="text-xs text-ink-faint">
                {t('dq.receipt.who', {
                    by: rows[0]?.published_by ?? '',
                    when: rows[0]?.published_at ?? '',
                })}
            </p>
        </>
    );
}
