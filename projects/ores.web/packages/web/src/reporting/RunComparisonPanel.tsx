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

import { useState, type ReactNode } from 'react';
import { Link, useSearchParams } from 'react-router';
import { useQuery } from '@tanstack/react-query';
import type {
    ComparisonLevel,
    ReportRunDetailView,
    RunComparisonRowView,
    RunInputDifferenceView,
} from '@ores/wire-protocol/browser';
import { api } from '../api/client.js';
import { useTranslation } from '../i18n/Provider.js';
import { ReadFailure } from '../operations/GridJobs.js';
import { localSource, RecordTable, type ListColumn } from '../refdata/RecordList.js';
import { reportRunPath } from '../shell/paths.js';
import { Detail, Notice, Tag } from '../ui/Primitives.js';
import { formatDateTime } from '../ui/Time.js';
import { ComparisonClassification } from './ComparisonClassification.js';
import { reportRunKey } from './ReportRunPage.js';
import {
    formatChange,
    formatFigure,
    formatPct,
    partsOf,
    qualifierOf,
    sideValue,
} from './comparisonModel.js';

/**
 * The comparison of a diff composite: its baseline and its candidate, the
 * engine each ran on and the cut each read, then what moved between them.
 *
 * The delta view states each figure's change and keeps only what moved past
 * the tolerance, largest first; the side by side view states both runs in full.
 * Keys in one run only and trades that failed in one run only have their own
 * sections, so a missing figure is never read as a figure that did not move.
 * The address holds the level, the view, the tolerance and the filter, so a
 * reader can send the view to a colleague.
 */

const LEVELS: readonly ComparisonLevel[] = ['measure', 'book', 'counterparty', 'trade'];
const VIEWS = ['delta', 'side'] as const;
type View = (typeof VIEWS)[number];

const FIELD = 'reporting.comparison';

/** A tolerance the reader typed, or nothing when it is not a finite figure at or above zero. */
export function toleranceOf(text: string | null): number | null {
    if (text === null || text.trim() === '') {
        return 0;
    }
    const figure = Number(text);
    return Number.isFinite(figure) && figure >= 0 ? figure : null;
}

export function RunComparisonPanel({ runId }: { readonly runId: string }): ReactNode {
    const { t } = useTranslation();
    const [search, setSearch] = useSearchParams();
    const level = LEVELS.find((candidate) => candidate === search.get('by')) ?? 'measure';
    const view: View = search.get('view') === 'side' ? 'side' : 'delta';
    const tolerance = toleranceOf(search.get('tolerance')) ?? 0;
    const onlyMoved = view === 'delta' && search.get('moved') !== 'all';
    const [typed, setTyped] = useState(search.get('tolerance') ?? '');

    const comparison = useQuery({
        queryKey: ['reporting-run-comparison', runId, level, tolerance, onlyMoved],
        queryFn: () => api.reportRunComparison(runId, level, tolerance, onlyMoved),
        meta: { quiet: true },
    });

    const choose = (changes: Readonly<Record<string, string | null>>): void => {
        const params = new URLSearchParams(search);
        for (const [name, value] of Object.entries(changes)) {
            if (value === null) {
                params.delete(name);
            } else {
                params.set(name, value);
            }
        }
        setSearch(params, { replace: true });
    };
    const typedTolerance = toleranceOf(typed);
    const commitTolerance = (): void => {
        if (typedTolerance !== null) {
            choose({ tolerance: typedTolerance === 0 ? null : String(typedTolerance) });
        }
    };

    const answer = comparison.data;
    const parts = partsOf(answer?.rows ?? []);
    const nameOf = (key: string): string => {
        if (key === '') {
            return t(`${FIELD}.unassigned`);
        }
        return answer?.names[key] ?? key;
    };

    return (
        <div className="space-y-6">
            {answer !== undefined && answer.baseline_id !== '' && (
                <Sides baselineId={answer.baseline_id} candidateId={answer.candidate_id} />
            )}
            <section className="card space-y-4 p-6">
                <div className="flex flex-wrap items-center gap-4 text-sm">
                    <label className="flex items-center gap-2">
                        <span className="text-ink-faint">{t(`${FIELD}.view`)}</span>
                        <select
                            aria-label={t(`${FIELD}.view`)}
                            value={view}
                            onChange={(event) =>
                                choose({ view: event.target.value === 'side' ? 'side' : null })
                            }
                            className="rounded border border-line bg-surface px-2 py-1"
                        >
                            {VIEWS.map((candidate) => (
                                <option key={candidate} value={candidate}>
                                    {t(`${FIELD}.views.${candidate}`)}
                                </option>
                            ))}
                        </select>
                    </label>
                    <label className="flex items-center gap-2">
                        <span className="text-ink-faint">{t(`${FIELD}.level`)}</span>
                        <select
                            aria-label={t(`${FIELD}.level`)}
                            value={level}
                            onChange={(event) => choose({ by: event.target.value })}
                            className="rounded border border-line bg-surface px-2 py-1"
                        >
                            {LEVELS.map((candidate) => (
                                <option key={candidate} value={candidate}>
                                    {t(`${FIELD}.levels.${candidate}`)}
                                </option>
                            ))}
                        </select>
                    </label>
                    <label className="flex items-center gap-2">
                        <span className="text-ink-faint">{t(`${FIELD}.tolerance`)}</span>
                        <input
                            aria-label={t(`${FIELD}.tolerance`)}
                            aria-invalid={typedTolerance === null}
                            inputMode="decimal"
                            value={typed}
                            placeholder="0"
                            onChange={(event) => setTyped(event.target.value)}
                            onBlur={commitTolerance}
                            onKeyDown={(event) => {
                                if (event.key === 'Enter') {
                                    commitTolerance();
                                }
                            }}
                            className="w-28 rounded border border-line bg-surface px-2 py-1"
                        />
                    </label>
                    {view === 'delta' && (
                        <label className="flex items-center gap-2">
                            <input
                                type="checkbox"
                                checked={onlyMoved}
                                onChange={(event) =>
                                    choose({ moved: event.target.checked ? null : 'all' })
                                }
                            />
                            <span>{t(`${FIELD}.onlyMoved`)}</span>
                        </label>
                    )}
                </div>
                {typedTolerance === null && (
                    <p className="text-sm text-down">{t(`${FIELD}.badTolerance`)}</p>
                )}
                {comparison.isPending && (
                    <p className="text-sm text-ink-muted">{t('common.loading')}</p>
                )}
                {comparison.isError && (
                    <ReadFailure
                        error={comparison.error}
                        onRetry={() => void comparison.refetch()}
                    />
                )}
                {answer !== undefined && answer.result.code === 'inputs_differ' && (
                    <InputDifferences differences={answer.differences} />
                )}
                {answer !== undefined && answer.result.code !== 'inputs_differ' && (
                    <>
                        <h2 className="text-lg font-medium">{t(`${FIELD}.sections.result`)}</h2>
                        <FigureTable
                            id={`result-${view}-${level}-${tolerance}-${onlyMoved}`}
                            rows={parts.result}
                            level={level}
                            view={view}
                            nameOf={nameOf}
                            empty={t(`${FIELD}.none`)}
                        />
                    </>
                )}
            </section>
            {answer !== undefined && answer.result.code !== 'inputs_differ' && (
                <>
                    <ComparisonClassification runId={runId} tolerance={tolerance} />
                    <section className="card space-y-4 p-6">
                        <h2 className="text-lg font-medium">{t(`${FIELD}.sections.oneRun`)}</h2>
                        <OneRunTable rows={parts.oneRun} level={level} nameOf={nameOf} />
                    </section>
                    <section className="card space-y-4 p-6">
                        <h2 className="text-lg font-medium">{t(`${FIELD}.sections.failed`)}</h2>
                        <FailedTable rows={parts.failed} />
                    </section>
                    <section className="card space-y-4 p-6">
                        <h2 className="text-lg font-medium">{t(`${FIELD}.sections.execution`)}</h2>
                        {/* An execution row's group is a run statistic's own key, not a book or a counterparty, so it is drawn as stated. */}
                        <FigureTable
                            id={`execution-${view}-${level}-${tolerance}-${onlyMoved}`}
                            rows={parts.execution}
                            level={level}
                            view={view}
                            nameOf={(key) => key}
                            empty={t(`${FIELD}.none`)}
                        />
                    </section>
                </>
            )}
        </div>
    );
}

/** The two runs compared: each one's name, the engine it ran on and the cut it read. */
function Sides({
    baselineId,
    candidateId,
}: {
    readonly baselineId: string;
    readonly candidateId: string;
}): ReactNode {
    return (
        <div className="grid gap-4 md:grid-cols-2">
            <Side role="baseline" runId={baselineId} />
            <Side role="candidate" runId={candidateId} />
        </div>
    );
}

function Side({
    role,
    runId,
}: {
    readonly role: 'baseline' | 'candidate';
    readonly runId: string;
}): ReactNode {
    const { t, language } = useTranslation();
    const run = useQuery({
        queryKey: reportRunKey(runId),
        queryFn: () => api.reportRun(runId),
        meta: { quiet: true },
    });
    const detail: ReportRunDetailView | undefined = run.data;
    const cut =
        detail === undefined || detail.cut_id === null
            ? t(`${FIELD}.noCut`)
            : [
                  detail.cut_label ?? detail.cut_id.slice(0, 8),
                  detail.cut_timepoint === null
                      ? ''
                      : formatDateTime(detail.cut_timepoint, language),
              ]
                  .filter((part) => part !== '')
                  .join(' · ');
    return (
        <section className="card space-y-3 p-6">
            <div className="flex items-center gap-2">
                <Tag tone={role === 'baseline' ? 'muted' : 'accent'}>{t(`${FIELD}.${role}`)}</Tag>
                <Link to={reportRunPath(runId)} className="text-accent hover:text-accent-bright">
                    {detail?.name ?? `${runId.slice(0, 8)}…`}
                </Link>
            </div>
            <dl className="grid gap-3 sm:grid-cols-2">
                <Detail
                    label={t(`${FIELD}.engine`)}
                    value={detail?.engine_version ?? t(`${FIELD}.noEngine`)}
                />
                <Detail
                    label={t('reporting.device.label')}
                    value={
                        detail === undefined || detail.device === null
                            ? '—'
                            : t(`reporting.device.names.${detail.device}`)
                    }
                />
                <Detail label={t(`${FIELD}.cut`)} value={cut} />
            </dl>
        </section>
    );
}

/** The inputs two runs read differently, which stop their figures being compared. */
function InputDifferences({
    differences,
}: {
    readonly differences: readonly RunInputDifferenceView[];
}): ReactNode {
    const { t } = useTranslation();
    return (
        <div className="space-y-3">
            <Notice tone="warn">{t(`${FIELD}.inputsDiffer`)}</Notice>
            <RecordTable<RunInputDifferenceView>
                source={localSource<RunInputDifferenceView>({
                    key: 'comparison-inputs',
                    rows: differences,
                    revision: String(differences.length),
                })}
                plural={t(`${FIELD}.plural`)}
                keyOf={(row) => `${row.input}-${row.subject}`}
                columns={[
                    { id: 'input', header: t(`${FIELD}.columns.input`), cell: (row) => row.input },
                    {
                        id: 'subject',
                        header: t(`${FIELD}.columns.subject`),
                        mono: true,
                        cell: (row) => row.subject,
                    },
                    {
                        id: 'baseline',
                        header: t(`${FIELD}.baseline`),
                        cell: (row) => row.baseline ?? '—',
                    },
                    {
                        id: 'candidate',
                        header: t(`${FIELD}.candidate`),
                        cell: (row) => row.candidate ?? '—',
                    },
                ]}
            />
        </div>
    );
}

/** A row's identity, unique within one part of a comparison. */
const keyOfRow = (row: RunComparisonRowView): string =>
    [
        row.section,
        row.group_key,
        row.store,
        row.family,
        row.measure,
        row.currency,
        row.scenario,
        row.factor,
        row.detail,
    ].join('|');

/** The columns that say what a row is about, at the level it was read. */
function aboutColumns(
    level: ComparisonLevel,
    nameOf: (key: string) => string,
    t: (key: string) => string,
): ListColumn<RunComparisonRowView>[] {
    return [
        ...(level === 'measure'
            ? []
            : [
                  {
                      id: 'group',
                      header: t(`${FIELD}.levels.${level}`),
                      mono: level === 'trade',
                      cell: (row: RunComparisonRowView) => nameOf(row.group_key),
                  },
              ]),
        { id: 'family', header: t(`${FIELD}.columns.family`), cell: (row) => row.family },
        { id: 'measure', header: t(`${FIELD}.columns.measure`), cell: (row) => row.measure },
        { id: 'currency', header: t(`${FIELD}.columns.currency`), cell: (row) => row.currency },
        ...(level === 'trade'
            ? [
                  {
                      id: 'qualifier',
                      header: t(`${FIELD}.columns.qualifier`),
                      cell: (row: RunComparisonRowView) => qualifierOf(row),
                  },
              ]
            : []),
    ];
}

/** The figures both runs hold: with their change in the delta view, side by side otherwise. */
function FigureTable({
    id,
    rows,
    level,
    view,
    nameOf,
    empty,
}: {
    readonly id: string;
    readonly rows: readonly RunComparisonRowView[];
    readonly level: ComparisonLevel;
    readonly view: View;
    readonly nameOf: (key: string) => string;
    readonly empty: string;
}): ReactNode {
    const { t } = useTranslation();
    if (rows.length === 0) {
        return <p className="text-sm text-ink-muted">{empty}</p>;
    }
    const sides: ListColumn<RunComparisonRowView>[] = [
        {
            id: 'baseline',
            header: t(`${FIELD}.baseline`),
            numeric: true,
            cell: (row) => sideValue(row.baseline_value, row.baseline_text),
        },
        {
            id: 'candidate',
            header: t(`${FIELD}.candidate`),
            numeric: true,
            cell: (row) => sideValue(row.candidate_value, row.candidate_text),
        },
    ];
    const delta: ListColumn<RunComparisonRowView>[] = [
        {
            id: 'change',
            header: t(`${FIELD}.columns.change`),
            numeric: true,
            cell: (row) => (
                <span className={row.change !== null && row.change < 0 ? 'text-down' : ''}>
                    {formatChange(row.change)}
                </span>
            ),
        },
        {
            id: 'changePct',
            header: t(`${FIELD}.columns.changePct`),
            numeric: true,
            cell: (row) => formatPct(row.change_pct),
        },
        ...(level === 'trade'
            ? []
            : [
                  {
                      id: 'moved',
                      header: t(`${FIELD}.columns.moved`),
                      numeric: true,
                      cell: (row: RunComparisonRowView) =>
                          `${row.moved} / ${row.moved + row.unchanged}`,
                  },
              ]),
    ];
    return (
        <RecordTable<RunComparisonRowView>
            source={localSource<RunComparisonRowView>({
                key: `comparison-${id}`,
                rows,
                revision: `${id}:${rows.length}`,
                searchOf: (row) =>
                    `${nameOf(row.group_key)} ${row.family} ${row.measure} ${row.currency}`,
            })}
            plural={t(`${FIELD}.plural`)}
            keyOf={keyOfRow}
            columns={[
                ...aboutColumns(level, nameOf, t),
                ...sides,
                ...(view === 'delta' ? delta : []),
            ]}
        />
    );
}

/** The keys, and the families, only one of the two runs holds. */
function OneRunTable({
    rows,
    level,
    nameOf,
}: {
    readonly rows: readonly RunComparisonRowView[];
    readonly level: ComparisonLevel;
    readonly nameOf: (key: string) => string;
}): ReactNode {
    const { t } = useTranslation();
    if (rows.length === 0) {
        return <p className="text-sm text-ink-muted">{t(`${FIELD}.noOneRun`)}</p>;
    }
    return (
        <RecordTable<RunComparisonRowView>
            source={localSource<RunComparisonRowView>({
                key: `comparison-one-run-${level}`,
                rows,
                revision: String(rows.length),
                searchOf: (row) => `${row.group_key} ${row.family} ${row.measure}`,
            })}
            plural={t(`${FIELD}.plural`)}
            keyOf={keyOfRow}
            columns={[
                {
                    id: 'side',
                    header: t(`${FIELD}.columns.side`),
                    cell: (row) => <Tag tone="warn">{t(`${FIELD}.sides.${row.section}`)}</Tag>,
                },
                {
                    id: 'key',
                    header: t(`${FIELD}.columns.key`),
                    mono: true,
                    cell: (row) =>
                        row.section === 'family_one_run_only'
                            ? row.family
                            : `${row.group_key}${qualifierOf(row) === '' ? '' : ` · ${qualifierOf(row)}`}`,
                },
                { id: 'family', header: t(`${FIELD}.columns.family`), cell: (row) => row.family },
                {
                    id: 'measure',
                    header: t(`${FIELD}.columns.measure`),
                    cell: (row) => row.measure,
                },
                {
                    id: 'currency',
                    header: t(`${FIELD}.columns.currency`),
                    cell: (row) => row.currency,
                },
                {
                    id: 'value',
                    header: t(`${FIELD}.columns.value`),
                    numeric: true,
                    cell: (row) =>
                        row.section === 'family_one_run_only'
                            ? t(`${FIELD}.keys`, {
                                  count: formatFigure(row.baseline_only + row.candidate_only),
                              })
                            : row.section === 'baseline_only'
                              ? sideValue(row.baseline_value, row.baseline_text)
                              : sideValue(row.candidate_value, row.candidate_text),
                },
            ]}
        />
    );
}

/** The trades only one of the two runs failed to value, with what the run said. */
function FailedTable({ rows }: { readonly rows: readonly RunComparisonRowView[] }): ReactNode {
    const { t } = useTranslation();
    if (rows.length === 0) {
        return <p className="text-sm text-ink-muted">{t(`${FIELD}.noFailed`)}</p>;
    }
    return (
        <RecordTable<RunComparisonRowView>
            source={localSource<RunComparisonRowView>({
                key: 'comparison-failed',
                rows,
                revision: String(rows.length),
                searchOf: (row) => `${row.group_key} ${row.detail}`,
            })}
            plural={t(`${FIELD}.plural`)}
            keyOf={keyOfRow}
            columns={[
                {
                    id: 'side',
                    header: t(`${FIELD}.columns.side`),
                    cell: (row) => <Tag tone="down">{t(`${FIELD}.sides.${row.section}`)}</Tag>,
                },
                {
                    id: 'trade',
                    header: t(`${FIELD}.levels.trade`),
                    mono: true,
                    cell: (row) => row.group_key,
                },
                {
                    id: 'message',
                    header: t(`${FIELD}.columns.message`),
                    cell: (row) => row.detail,
                },
            ]}
        />
    );
}
