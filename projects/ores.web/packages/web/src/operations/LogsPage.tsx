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
 * Read the telemetry logs, from
 * doc/knowledge/journeys/operations/journey_read_the_telemetry_logs.org.
 *
 * The filter bar is the prototype's, in its order: range, level, source,
 * service, component, tag and message, combining with AND as the read's query
 * does. The table is the prototype's columns, and the paging line states the
 * entries a page shows out of everything the filter matches.
 *
 * The chart above the table counts the same filter per time bucket, so it covers
 * the whole range however far the person has paged. A click on a bar narrows the
 * table to that bucket, and the chart keeps the range so the spike stays in
 * view; clicking the bar again clears the window.
 *
 * The source list offers `server` alone. Every stored entry is stamped
 * `source=server`, nothing publishes a client entry, and the journey says the
 * screen must not offer a filter value that can never match; the `client`
 * value the prototype drew is therefore left out rather than answered with an
 * empty page forever. The level list carries the store's own lower-case words
 * for the same reason.
 *
 * The service list is the deployment's expected services, because the store
 * stamps each entry with the name of the service that wrote it. The names are
 * the ones the roster states, so a service is offered once however many
 * instances it runs.
 *
 * Times are the entries' UTC emission times, labelled as such. The read time
 * is the deployment's, stamped by the gateway, because no entry carries it and a
 * browser's own clock would date the reading by a time the deployment never
 * measured.
 */

import { useRef, useState, type ReactNode } from 'react';
import { useQuery } from '@tanstack/react-query';
import { fromWireTimestamp, isWireTimestamp } from '@ores/wire-protocol/browser';
import type { LogsView, WireTimestamp } from '@ores/wire-protocol/browser';
import { api, type LogsRange } from '../api/client.js';
import { useTranslation } from '../i18n/Provider.js';
import { Button, Input, Notice, PageHeader, Select, Tag } from '../ui/Primitives.js';
import { useDismiss } from '../ui/useDismiss.js';
import { GapPanel, type ScreenGap } from './OperationsParts.js';
import { RelatedJourneys, type JourneyId } from './RelatedJourneys.js';
import { AreaTrail } from '../shell/AreaTrail.js';
import { SERVICES_QUERY_KEY } from './InstallationHealth.js';
import { LogsHistogram, bucketWindow, clockRange, selectedBucket } from './LogsHistogram.js';
import { Link } from 'react-router';
import { PATHS } from '../shell/paths.js';

/** The range presets the screen offers, in the order it shows them. */
const RANGES: readonly LogsRange[] = ['15m', '1h', '6h', '24h'];

/**
 * The severity words the store holds, lower case as the sink writes them.
 *
 * The read's level filter is an equality, so the words offered must be the
 * words stored. The prototype offered them upper case, which could never
 * match.
 */
const LEVELS = ['error', 'warn', 'info', 'debug'] as const;
type LogLevel = (typeof LEVELS)[number];

/**
 * The source words the store can hold.
 *
 * `server` alone: the ingest stamps every entry it stores as a server entry,
 * and no client publisher exists, so offering `client` would be a filter that
 * can never match.
 */
const SOURCES = ['server'] as const;

/** The journeys that carry on from this one, in the order its page names them. */
const JOURNEYS: readonly JourneyId[] = [
    'ED949529-0A80-4661-BBAC-E5DB7A6E5828',
    '7B820710-161C-4926-B5AA-5EF2772A3652',
    'EE26E58C-F389-4E82-BF96-EC5324F9F795',
    '22AC8DD8-A440-4330-9992-47A5E9985473',
    'C3D59907-9D6A-448C-9A61-9E750755BBFB',
];

/** Where the logs read's answer is cached, by the filter and page it read. */
export const LOGS_QUERY_KEY = 'operations-logs' as const;

/** Where the histogram is cached, by the filter it counted. */
export const LOGS_HISTOGRAM_QUERY_KEY = 'operations-logs-histogram' as const;

/** The entries one page holds, which the reply states beside its total. */
export const LOGS_PAGE_SIZE = 100;

/** The filters the screen holds, before any of them is applied. */
export interface LogsFilter {
    readonly range: LogsRange;
    readonly level: string;
    readonly source: string;
    readonly services: readonly string[];
    readonly component: string;
    readonly tag: string;
    readonly message: string;
}

/** The filter the screen opens on: a recent range, with everything else off. */
export const DEFAULT_LOGS_FILTER: LogsFilter = {
    range: '1h',
    level: '',
    source: '',
    services: [],
    component: '',
    tag: '',
    message: '',
};

/** The two instants a click on a bar narrowed the table to. */
export interface LogsDrill {
    readonly start: WireTimestamp;
    readonly end: WireTimestamp;
}

/**
 * The instant a stored entry was emitted, as a wall clock a person reads, in
 * UTC.
 *
 * Nothing when the time is unreadable, because a line dated wrongly is worse
 * than a line left undated.
 */
export function logTime(at: string | null): string | undefined {
    if (at === null || !isWireTimestamp(at)) {
        return undefined;
    }
    const iso = fromWireTimestamp(at).toISOString();
    return `${iso.slice(0, 10)} ${iso.slice(11, 19)} UTC`;
}

/** Whether two services filters name the same set, in any order. */
export function sameServices(left: readonly string[], right: readonly string[]): boolean {
    return left.length === right.length && left.every((name) => right.includes(name));
}

/** Whether two filters name the same read, field by field. */
export function sameFilter(left: LogsFilter, right: LogsFilter): boolean {
    return (
        left.range === right.range &&
        left.level === right.level &&
        left.source === right.source &&
        sameServices(left.services, right.services) &&
        left.component === right.component &&
        left.tag === right.tag &&
        left.message === right.message
    );
}

/** The entries a page shows, counting from one, or zeros when it shows none. */
export function shownRange(view: LogsView): { readonly from: number; readonly to: number } {
    const rows = view.entries.length;
    return rows === 0 ? { from: 0, to: 0 } : { from: view.offset + 1, to: view.offset + rows };
}

/** Whether a page waits before this one. */
export function hasPrevious(view: LogsView): boolean {
    return view.offset > 0;
}

/** Whether the total reaches past this page. */
export function hasNext(view: LogsView): boolean {
    return view.offset + view.limit < view.total;
}

/**
 * The tone one level is painted with.
 *
 * An error is red and a warning amber, because the two ask for different
 * things and a page of warnings must not hide the error among them. The chart
 * paints the same two colours, so a tag and a bar say the same thing.
 */
const LEVEL_TONES: Readonly<Record<LogLevel, 'warn' | 'down' | 'muted' | 'neutral'>> = {
    error: 'down',
    warn: 'warn',
    info: 'neutral',
    debug: 'muted',
};

/** The tone one level is painted with, for the levels the store holds. */
export function levelTone(level: string): 'warn' | 'down' | 'muted' | 'neutral' {
    const known = LEVELS.find((candidate) => candidate === level);
    return known === undefined ? 'neutral' : LEVEL_TONES[known];
}

/** A service the filter offers: the name it matches, and how a person reads it. */
export interface ServiceChoice {
    readonly name: string;
    readonly displayName: string;
    readonly description: string;
}

/** The services the roster states, once each, ordered by the name the read matches. */
export function serviceChoicesOf(
    rows: readonly {
        readonly service_name: string;
        readonly display_name: string;
        readonly description: string;
    }[],
): readonly ServiceChoice[] {
    const byName = new Map<string, ServiceChoice>();
    for (const row of rows) {
        if (!byName.has(row.service_name)) {
            byName.set(row.service_name, {
                name: row.service_name,
                displayName: row.display_name === '' ? row.service_name : row.display_name,
                description: row.description,
            });
        }
    }
    return [...byName.values()].sort((left, right) => left.name.localeCompare(right.name));
}

/**
 * The service filter: a combo box that keeps one or more source names.
 *
 * The list is the deployment's expected services, so a service appears once
 * however many instances it runs, and the chosen names travel as the store's
 * own source names.
 */
function ServicePicker({
    services,
    selected,
    onChange,
}: {
    readonly services: readonly ServiceChoice[];
    readonly selected: readonly string[];
    readonly onChange: (next: readonly string[]) => void;
}): ReactNode {
    const { t } = useTranslation();
    const [open, setOpen] = useState(false);
    const root = useRef<HTMLDivElement>(null);
    useDismiss(root, open, () => setOpen(false));

    const nameOf = (name: string): string =>
        services.find((choice) => choice.name === name)?.displayName ?? name;
    const summary =
        selected.length === 0
            ? t('operations.logs.service.any')
            : selected.length === 1
              ? nameOf(selected[0] ?? '')
              : t('operations.logs.service.selected', { count: selected.length });

    const toggle = (name: string): void => {
        onChange(
            selected.includes(name)
                ? selected.filter((candidate) => candidate !== name)
                : [...selected, name],
        );
    };

    return (
        <div className="flex flex-col gap-1 text-xs text-ink-muted">
            <span>{t('operations.logs.service.label')}</span>
            <div ref={root} className="relative">
                <button
                    type="button"
                    className="flex w-full items-center justify-between gap-2 rounded-md border border-line bg-surface-overlay px-3 py-2 text-left text-sm text-ink"
                    aria-expanded={open}
                    onClick={() => setOpen(!open)}
                >
                    <span className="truncate">{summary}</span>
                    <span aria-hidden className="text-ink-faint">
                        ▾
                    </span>
                </button>
                {open && (
                    <div className="absolute left-0 top-full z-30 mt-1 w-96 rounded-md border border-line bg-surface-overlay p-2 shadow-xl">
                        {services.length === 0 ? (
                            <p className="p-2 text-xs text-ink-faint">
                                {t('operations.logs.service.none')}
                            </p>
                        ) : (
                            <ul className="max-h-72 space-y-0.5 overflow-y-auto">
                                {services.map((choice) => (
                                    <li key={choice.name}>
                                        <label className="flex cursor-pointer items-start gap-2 rounded px-2 py-1.5 hover:bg-surface-hover">
                                            <input
                                                type="checkbox"
                                                className="mt-1"
                                                checked={selected.includes(choice.name)}
                                                onChange={() => toggle(choice.name)}
                                            />
                                            <span className="min-w-0">
                                                <span className="block truncate text-sm text-ink">
                                                    {choice.displayName}
                                                </span>
                                                <span className="block truncate font-mono text-[0.7rem] text-ink-faint">
                                                    {choice.name}
                                                </span>
                                                {choice.description !== '' && (
                                                    <span
                                                        className="block truncate text-[0.7rem] text-ink-muted"
                                                        title={choice.description}
                                                    >
                                                        {choice.description}
                                                    </span>
                                                )}
                                            </span>
                                        </label>
                                    </li>
                                ))}
                            </ul>
                        )}
                        {selected.length > 0 && (
                            <div className="mt-2 flex justify-end">
                                <Button size="sm" variant="secondary" onClick={() => onChange([])}>
                                    {t('operations.logs.service.clear')}
                                </Button>
                            </div>
                        )}
                    </div>
                )}
            </div>
        </div>
    );
}

/** The filter bar: the prototype's controls, in the prototype's order. */
function FilterBar({
    draft,
    services,
    onChange,
    onSearch,
}: {
    readonly draft: LogsFilter;
    readonly services: readonly ServiceChoice[];
    readonly onChange: (next: LogsFilter) => void;
    readonly onSearch: () => void;
}): ReactNode {
    const { t } = useTranslation();
    return (
        <section className="card flex flex-wrap items-end gap-4 p-4">
            <label className="flex flex-col gap-1 text-xs text-ink-muted">
                {t('operations.logs.range.label')}
                <Select
                    value={draft.range}
                    onChange={(event) =>
                        onChange({ ...draft, range: event.target.value as LogsRange })
                    }
                >
                    {RANGES.map((option) => (
                        <option key={option} value={option}>
                            {t(`operations.logs.range.${option}`)}
                        </option>
                    ))}
                </Select>
            </label>
            <label className="flex flex-col gap-1 text-xs text-ink-muted">
                {t('operations.logs.level.label')}
                <Select
                    value={draft.level}
                    onChange={(event) => onChange({ ...draft, level: event.target.value })}
                >
                    <option value="">{t('operations.logs.level.any')}</option>
                    {LEVELS.map((option) => (
                        <option key={option} value={option}>
                            {option}
                        </option>
                    ))}
                </Select>
            </label>
            <label className="flex flex-col gap-1 text-xs text-ink-muted">
                {t('operations.logs.source.label')}
                <Select
                    value={draft.source}
                    onChange={(event) => onChange({ ...draft, source: event.target.value })}
                >
                    <option value="">{t('operations.logs.source.any')}</option>
                    {SOURCES.map((option) => (
                        <option key={option} value={option}>
                            {option}
                        </option>
                    ))}
                </Select>
            </label>
            <ServicePicker
                services={services}
                selected={draft.services}
                onChange={(next) => onChange({ ...draft, services: next })}
            />
            <label className="flex flex-col gap-1 text-xs text-ink-muted">
                {t('operations.logs.component.label')}
                <Input
                    value={draft.component}
                    placeholder={t('operations.logs.component.placeholder')}
                    onChange={(event) => onChange({ ...draft, component: event.target.value })}
                />
            </label>
            <label className="flex flex-col gap-1 text-xs text-ink-muted">
                {t('operations.logs.tag.label')}
                <Input
                    value={draft.tag}
                    placeholder={t('operations.logs.tag.placeholder')}
                    onChange={(event) => onChange({ ...draft, tag: event.target.value })}
                />
            </label>
            <label className="flex flex-1 flex-col gap-1 text-xs text-ink-muted">
                {t('operations.logs.message.label')}
                <Input
                    value={draft.message}
                    placeholder={t('operations.logs.message.placeholder')}
                    onChange={(event) => onChange({ ...draft, message: event.target.value })}
                />
            </label>
            <Button variant="secondary" onClick={onSearch}>
                {t('operations.logs.search')}
            </Button>
        </section>
    );
}

/** The read-only table of entries the filter selected, and the paging line. */
function EntriesPanel({
    view,
    catalogueNames,
    onPrevious,
    onNext,
}: {
    readonly view: LogsView;
    readonly catalogueNames: ReadonlySet<string>;
    readonly onPrevious: () => void;
    readonly onNext: () => void;
}): ReactNode {
    const { t } = useTranslation();
    const { from, to } = shownRange(view);
    return (
        <section className="card space-y-4 p-6">
            <header className="flex flex-wrap items-baseline justify-between gap-2">
                <h2 className="text-lg font-medium">{t('operations.logs.entries.title')}</h2>
                <span className="text-xs text-ink-faint">
                    {t('operations.logs.entries.count', {
                        shown: view.entries.length,
                        total: view.total,
                    })}
                </span>
            </header>
            <table className="w-full text-sm">
                <thead className="text-left text-xs text-ink-faint">
                    <tr>
                        <th className="whitespace-nowrap py-1 pr-4 font-normal">
                            {t('operations.logs.columns.time')}
                        </th>
                        <th className="whitespace-nowrap py-1 pr-4 font-normal">
                            {t('operations.logs.columns.level')}
                        </th>
                        <th className="whitespace-nowrap py-1 pr-4 font-normal">
                            {t('operations.logs.columns.source')}
                        </th>
                        <th className="whitespace-nowrap py-1 pr-4 font-normal">
                            {t('operations.logs.columns.name')}
                        </th>
                        <th className="whitespace-nowrap py-1 pr-4 font-normal">
                            {t('operations.logs.columns.component')}
                        </th>
                        <th className="py-1 font-normal">{t('operations.logs.columns.message')}</th>
                    </tr>
                </thead>
                <tbody className="divide-y divide-line-subtle">
                    {view.entries.map((entry) => (
                        <tr key={entry.id}>
                            <td className="whitespace-nowrap py-2 pr-4 align-top font-mono">
                                {logTime(entry.timestamp) ?? '—'}
                            </td>
                            <td className="whitespace-nowrap py-2 pr-4 align-top">
                                <Tag tone={levelTone(entry.level)}>{entry.level}</Tag>
                            </td>
                            <td className="whitespace-nowrap py-2 pr-4 align-top font-mono">
                                {entry.source}
                            </td>
                            <td className="whitespace-nowrap py-2 pr-4 align-top font-mono">
                                {catalogueNames.has(entry.source_name) ? (
                                    <Link
                                        to={`${PATHS.serviceCatalogue}/${encodeURIComponent(entry.source_name)}`}
                                        className="text-accent underline"
                                    >
                                        {entry.source_name}
                                    </Link>
                                ) : (
                                    entry.source_name
                                )}
                            </td>
                            <td className="py-2 pr-4 align-top font-mono">
                                <span
                                    className="block max-w-[18rem] truncate"
                                    title={entry.component}
                                >
                                    {entry.component}
                                </span>
                            </td>
                            <td className="break-words py-2 align-top">{entry.message}</td>
                        </tr>
                    ))}
                </tbody>
            </table>
            <div className="flex flex-wrap items-center gap-3">
                <span className="text-xs text-ink-faint">
                    {t('operations.logs.entries.showing', { from, to, total: view.total })}
                </span>
                <Button
                    size="sm"
                    variant="secondary"
                    disabled={!hasPrevious(view)}
                    onClick={onPrevious}
                >
                    {t('operations.logs.entries.previous')}
                </Button>
                <Button size="sm" variant="secondary" disabled={!hasNext(view)} onClick={onNext}>
                    {t('operations.logs.entries.next')}
                </Button>
                <span className="text-xs text-ink-faint">
                    {t('operations.logs.entries.paging')}
                </span>
            </div>
        </section>
    );
}

/** The empty answer: a filter that matched nothing, stated as a state. */
function EmptyPanel(): ReactNode {
    const { t } = useTranslation();
    return (
        <section className="card space-y-4 p-6">
            <header className="flex flex-wrap items-baseline justify-between gap-2">
                <h2 className="text-lg font-medium">{t('operations.logs.entries.title')}</h2>
                <Tag tone="warn">{t('operations.logs.entries.nothingMatches')}</Tag>
            </header>
            <p className="text-sm text-ink-muted">{t('operations.logs.entries.empty')}</p>
            <p className="text-xs text-ink-faint">{t('operations.logs.entries.emptyHint')}</p>
        </section>
    );
}

export function LogsPage(): ReactNode {
    const { t } = useTranslation();
    const [draft, setDraft] = useState<LogsFilter>(DEFAULT_LOGS_FILTER);
    const [applied, setApplied] = useState<LogsFilter>(DEFAULT_LOGS_FILTER);
    const [drill, setDrill] = useState<LogsDrill | null>(null);
    const [offset, setOffset] = useState(0);
    const logs = useQuery({
        queryKey: [LOGS_QUERY_KEY, applied, offset, drill],
        queryFn: () => api.logs({ ...applied, ...(drill ?? {}), offset, limit: LOGS_PAGE_SIZE }),
    });
    const histogram = useQuery({
        queryKey: [LOGS_HISTOGRAM_QUERY_KEY, applied],
        queryFn: () => api.logsHistogram(applied),
    });
    const roster = useQuery({ queryKey: SERVICES_QUERY_KEY, queryFn: api.services });
    const services = serviceChoicesOf(roster.data ?? []);
    /*
     * The catalogue page knows the services the screen may link to. A source
     * name the catalogue does not carry stays text: a client that logs under a
     * name of its own has no entry to open.
     */
    const catalogueNames = new Set(services.map((choice) => choice.name));

    /*
     * Apply re-reads: a new filter moves the query to its own key and starts
     * at the first page, and the same filter asks the current key again, so
     * the person can refresh a reading without changing what they asked for.
     * A new filter also clears the drilled window: a bucket of the old filter
     * says nothing about the new one.
     */
    const search = (): void => {
        const wasDrilled = drill !== null;
        setDrill(null);
        if (!wasDrilled && offset === 0 && sameFilter(draft, applied)) {
            void logs.refetch();
            void histogram.refetch();
            return;
        }
        setOffset(0);
        setApplied(draft);
    };

    /*
     * A click on a bar narrows the table to the bucket, and a second click on
     * the same bar clears the window. The chart keeps the range either way, so
     * the spike the person came for stays in view.
     */
    const drillInto = (index: number | null): void => {
        if (index === null || histogram.data === undefined) {
            setDrill(null);
            setOffset(0);
            return;
        }
        const window = bucketWindow(histogram.data, index);
        if (window === null) {
            return;
        }
        setDrill(window);
        setOffset(0);
    };

    const selected = histogram.data === undefined ? null : selectedBucket(histogram.data, drill);
    const readAt = logs.data === undefined ? undefined : logTime(logs.data.read_at);
    const gaps: readonly ScreenGap[] = [
        {
            title: t('operations.logs.gap.client.title'),
            body: t('operations.logs.gap.client.body'),
            journey: t('operations.journeys.logs'),
        },
        {
            title: t('operations.logs.gap.and.title'),
            body: t('operations.logs.gap.and.body'),
            journey: t('operations.journeys.logs'),
        },
        {
            title: t('operations.logs.gap.suggest.title'),
            body: t('operations.logs.gap.suggest.body'),
            journey: t('operations.journeys.logs'),
        },
        {
            title: t('operations.logs.gap.sql.title'),
            body: t('operations.logs.gap.sql.body'),
            journey: t('operations.journeys.logs'),
        },
        {
            title: t('operations.logs.gap.stats.title'),
            body: t('operations.logs.gap.stats.body'),
            journey: t('operations.journeys.logs'),
        },
        {
            title: t('operations.logs.gap.permission.title'),
            body: t('operations.logs.gap.permission.body'),
            journey: t('operations.journeys.logs'),
        },
    ];

    return (
        <div className="space-y-6">
            <div>
                <AreaTrail area="operations" screen={t('operations.screens.logs')} />
                <PageHeader
                    title={t('operations.logs.title')}
                    description={t('operations.logs.description')}
                    actions={
                        <div className="flex items-center gap-3">
                            {readAt !== undefined && (
                                <span className="text-xs text-ink-faint">
                                    {t('operations.logs.readAt', { at: readAt })}
                                </span>
                            )}
                        </div>
                    }
                />
            </div>

            <FilterBar draft={draft} services={services} onChange={setDraft} onSearch={search} />

            <section className="card space-y-3 p-6">
                <header className="flex flex-wrap items-baseline justify-between gap-2">
                    <div>
                        <h2 className="text-lg font-medium">{t('operations.logs.chart.title')}</h2>
                        <p className="text-xs text-ink-faint">
                            {t('operations.logs.chart.description')}
                        </p>
                    </div>
                    {drill !== null && (
                        <div className="flex items-center gap-3">
                            <span className="text-xs text-ink-muted">
                                {t('operations.logs.chart.drilled', {
                                    range: clockRange(
                                        fromWireTimestamp(drill.start),
                                        fromWireTimestamp(drill.end),
                                    ),
                                })}
                            </span>
                            <Button size="sm" variant="secondary" onClick={() => drillInto(null)}>
                                {t('operations.logs.chart.clear')}
                            </Button>
                        </div>
                    )}
                </header>
                {histogram.isPending ? (
                    <p className="text-sm text-ink-muted">{t('common.loading')}</p>
                ) : histogram.isError ? (
                    <Notice tone="error">{histogram.error.message}</Notice>
                ) : (
                    <LogsHistogram view={histogram.data} selected={selected} onSelect={drillInto} />
                )}
            </section>

            {logs.isPending ? (
                <p className="text-sm text-ink-muted">{t('common.loading')}</p>
            ) : logs.isError ? (
                <Notice tone="error">{logs.error.message}</Notice>
            ) : logs.data.entries.length === 0 ? (
                <EmptyPanel />
            ) : (
                <EntriesPanel
                    view={logs.data}
                    catalogueNames={catalogueNames}
                    onPrevious={() => setOffset(Math.max(0, offset - LOGS_PAGE_SIZE))}
                    onNext={() => setOffset(offset + LOGS_PAGE_SIZE)}
                />
            )}

            <GapPanel gaps={gaps} />
            <RelatedJourneys ids={JOURNEYS} />
        </div>
    );
}
