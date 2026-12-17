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

import { useState, type ReactNode } from 'react';
import { useMutation, useQuery, useQueryClient } from '@tanstack/react-query';
import type { ClassifiedDifferenceView, ComparisonSignoffView } from '@ores/wire-protocol/browser';
import { api } from '../api/client.js';
import { errorMessage } from '../api/errors.js';
import { useTranslation } from '../i18n/Provider.js';
import { ReadFailure } from '../operations/GridJobs.js';
import { localSource, RecordTable } from '../refdata/RecordList.js';
import { Button, Notice, Tag } from '../ui/Primitives.js';
import { formatDateTime } from '../ui/Time.js';
import { formatChange, formatFigure } from './comparisonModel.js';

/**
 * The comparison of a diff composite read against what the candidate's engine
 * is expected to change, and the request that asks for it to be signed off.
 *
 * Each trade-level difference is expected, when one of the engine's stated
 * changes explains it, or unexpected; an expected change no difference shows is
 * listed as missing. The unexpected differences come first, because they are
 * what a signer must account for. The person who started the composite asks for
 * the sign-off; the inbox keeps that person from deciding it.
 */

const FIELD = 'reporting.comparison.classification';
const CLASSES = ['unexpected', 'expected', 'expected_missing'] as const;
type ClassCode = (typeof CLASSES)[number];

const TONE: Record<ClassCode, 'down' | 'up' | 'warn'> = {
    unexpected: 'down',
    expected: 'up',
    expected_missing: 'warn',
};

/** The differences of one class, in the order the database gave them. */
export function byClass(
    rows: readonly ClassifiedDifferenceView[],
): Record<ClassCode, ClassifiedDifferenceView[]> {
    const out: Record<ClassCode, ClassifiedDifferenceView[]> = {
        unexpected: [],
        expected: [],
        expected_missing: [],
    };
    for (const row of rows) {
        out[row.class_code].push(row);
    }
    return out;
}

/** The states of a request nobody has decided yet; one such request is enough. */
const OPEN_STATES: ReadonlySet<string> = new Set(['waiting', 'held']);

const SIGNOFF_STATES = new Set([
    'waiting',
    'held',
    'approved',
    'apply_failed',
    'refused',
    'withdrawn',
    'expired',
]);

const signoffsKey = (runId: string): readonly unknown[] => [
    'reporting-run-comparison-signoffs',
    runId,
];

export function ComparisonClassification({
    runId,
    tolerance,
}: {
    readonly runId: string;
    readonly tolerance: number;
}): ReactNode {
    const { t } = useTranslation();
    const classified = useQuery({
        queryKey: ['reporting-run-classification', runId, tolerance],
        queryFn: async () =>
            (await api.reportRunComparison(runId, 'trade', tolerance, true, true)).classified,
        meta: { quiet: true },
    });
    const [shown, setShown] = useState<ClassCode>('unexpected');
    const groups = byClass(classified.data ?? []);

    return (
        <section className="card space-y-4 p-6">
            <h2 className="text-lg font-medium">{t(`${FIELD}.title`)}</h2>
            <p className="text-sm text-ink-muted">{t(`${FIELD}.intro`)}</p>
            {classified.isPending && (
                <p className="text-sm text-ink-muted">{t('common.loading')}</p>
            )}
            {classified.isError && (
                <ReadFailure error={classified.error} onRetry={() => void classified.refetch()} />
            )}
            {classified.data !== undefined && (
                <>
                    <div className="flex flex-wrap gap-2" role="tablist">
                        {CLASSES.map((code) => (
                            <button
                                key={code}
                                type="button"
                                role="tab"
                                aria-selected={shown === code}
                                onClick={() => setShown(code)}
                                className={
                                    shown === code
                                        ? 'rounded border border-line-strong px-2 py-1'
                                        : 'rounded border border-transparent px-2 py-1'
                                }
                            >
                                <Tag tone={TONE[code]}>
                                    {t(`${FIELD}.classes.${code}`, {
                                        count: formatFigure(groups[code].length),
                                    })}
                                </Tag>
                            </button>
                        ))}
                    </div>
                    <ClassTable code={shown} rows={groups[shown]} />
                    <Signoff
                        runId={runId}
                        tolerance={tolerance}
                        unexpected={groups.unexpected.length}
                    />
                </>
            )}
        </section>
    );
}

function ClassTable({
    code,
    rows,
}: {
    readonly code: ClassCode;
    readonly rows: readonly ClassifiedDifferenceView[];
}): ReactNode {
    const { t } = useTranslation();
    if (rows.length === 0) {
        return <p className="text-sm text-ink-muted">{t(`${FIELD}.none.${code}`)}</p>;
    }
    if (code === 'expected_missing') {
        return (
            <RecordTable<ClassifiedDifferenceView>
                source={localSource<ClassifiedDifferenceView>({
                    key: 'comparison-expected-missing',
                    rows,
                    revision: String(rows.length),
                    searchOf: (row) => `${row.family} ${row.measure} ${row.trade_type}`,
                })}
                plural={t(`${FIELD}.plural`)}
                keyOf={(row) => row.expected_change_id ?? row.description}
                columns={[
                    {
                        id: 'difference',
                        header: t(`${FIELD}.columns.difference`),
                        cell: (row) => t(`${FIELD}.differences.${row.difference}`),
                    },
                    {
                        id: 'family',
                        header: t(`${FIELD}.columns.family`),
                        cell: (row) => row.family,
                    },
                    {
                        id: 'selector',
                        header: t(`${FIELD}.columns.selector`),
                        cell: (row) => row.measure || row.trade_type || t(`${FIELD}.any`),
                    },
                    {
                        id: 'description',
                        header: t(`${FIELD}.columns.description`),
                        cell: (row) => row.description,
                    },
                ]}
            />
        );
    }
    return (
        <RecordTable<ClassifiedDifferenceView>
            source={localSource<ClassifiedDifferenceView>({
                key: `comparison-classified-${code}`,
                rows,
                revision: String(rows.length),
                searchOf: (row) =>
                    `${row.subject_id} ${row.family} ${row.measure} ${row.trade_type}`,
            })}
            plural={t(`${FIELD}.plural`)}
            keyOf={(row) =>
                [
                    row.family,
                    row.measure,
                    row.subject_id,
                    row.currency,
                    row.scenario,
                    row.factor,
                    row.detail,
                ].join('|')
            }
            columns={[
                {
                    id: 'difference',
                    header: t(`${FIELD}.columns.difference`),
                    cell: (row) => t(`${FIELD}.differences.${row.difference}`),
                },
                {
                    id: 'subject',
                    header: t(`${FIELD}.columns.subject`),
                    mono: true,
                    cell: (row) => row.subject_id,
                },
                {
                    id: 'tradeType',
                    header: t(`${FIELD}.columns.tradeType`),
                    cell: (row) => row.trade_type,
                },
                {
                    id: 'family',
                    header: t(`${FIELD}.columns.family`),
                    cell: (row) => row.family,
                },
                {
                    id: 'measure',
                    header: t(`${FIELD}.columns.measure`),
                    cell: (row) => row.measure,
                },
                {
                    id: 'change',
                    header: t(`${FIELD}.columns.change`),
                    numeric: true,
                    cell: (row) => (row.change === null ? '' : formatChange(row.change)),
                },
                ...(code === 'expected'
                    ? [
                          {
                              id: 'description',
                              header: t(`${FIELD}.columns.description`),
                              cell: (row: ClassifiedDifferenceView) => row.description,
                          },
                      ]
                    : []),
            ]}
        />
    );
}

/** The sign-off requests raised for the composite, and the control that raises one. */
function Signoff({
    runId,
    tolerance,
    unexpected,
}: {
    readonly runId: string;
    readonly tolerance: number;
    readonly unexpected: number;
}): ReactNode {
    const { t } = useTranslation();
    const queries = useQueryClient();
    const [reason, setReason] = useState('');
    const signoffs = useQuery({
        queryKey: signoffsKey(runId),
        queryFn: () => api.reportRunComparisonSignoffs(runId),
        meta: { quiet: true },
    });
    const raise = useMutation({
        mutationFn: async () => await api.raiseComparisonSignoff(runId, reason.trim(), tolerance),
        onSuccess: () => {
            setReason('');
            void queries.invalidateQueries({ queryKey: signoffsKey(runId) });
        },
    });
    const open = (signoffs.data ?? []).some(
        (one) => one.state !== null && OPEN_STATES.has(one.state),
    );

    return (
        <div className="space-y-3 border-t border-line pt-4">
            <h3 className="font-medium">{t(`${FIELD}.signoff.title`)}</h3>
            {(signoffs.data ?? []).map((one) => (
                <SignoffLine key={one.request_id} signoff={one} />
            ))}
            {signoffs.data !== undefined && signoffs.data.length === 0 && (
                <p className="text-sm text-ink-muted">{t(`${FIELD}.signoff.none`)}</p>
            )}
            {raise.isError && <Notice tone="error">{errorMessage(raise.error)}</Notice>}
            {!open && (
                <div className="space-y-2">
                    {unexpected > 0 && (
                        <p className="text-sm text-ink-muted">
                            {t(`${FIELD}.signoff.unexpectedNote`, {
                                count: formatFigure(unexpected),
                            })}
                        </p>
                    )}
                    <textarea
                        aria-label={t(`${FIELD}.signoff.reason`)}
                        placeholder={t(`${FIELD}.signoff.reason`)}
                        value={reason}
                        maxLength={2000}
                        onChange={(event) => setReason(event.target.value)}
                        className="w-full rounded border border-line bg-surface px-2 py-1 text-sm"
                        rows={3}
                    />
                    <Button
                        variant="primary"
                        disabled={reason.trim() === ''}
                        pending={raise.isPending}
                        onClick={() => raise.mutate()}
                    >
                        {t(`${FIELD}.signoff.ask`)}
                    </Button>
                </div>
            )}
        </div>
    );
}

function SignoffLine({ signoff }: { readonly signoff: ComparisonSignoffView }): ReactNode {
    const { t, language } = useTranslation();
    const state =
        signoff.state !== null && SIGNOFF_STATES.has(signoff.state) ? signoff.state : 'unknown';
    const tone = state === 'approved' ? 'up' : state === 'refused' ? 'down' : 'warn';
    return (
        <div className="flex flex-wrap items-center gap-3 text-sm">
            <Tag tone={tone}>{t(`${FIELD}.signoff.states.${state}`)}</Tag>
            <span>
                {t(`${FIELD}.signoff.counts`, {
                    expected: formatFigure(signoff.expected),
                    unexpected: formatFigure(signoff.unexpected),
                    missing: formatFigure(signoff.missing),
                })}
            </span>
            <span className="text-ink-muted">
                {t(`${FIELD}.signoff.raised`, {
                    who: signoff.raised_by,
                    when:
                        signoff.raised_at === null
                            ? ''
                            : formatDateTime(signoff.raised_at, language),
                })}
            </span>
        </div>
    );
}
