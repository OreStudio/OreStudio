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

import { useQuery, useQueryClient } from '@tanstack/react-query';
import { useState, type ReactNode } from 'react';
import { useLocation } from 'react-router';
import {
    fromWireTimestamp,
    type WireTimestamp,
    type WorkflowProgress,
} from '@ores/wire-protocol/browser';
import { z } from 'zod';
import { api } from '../api/client.js';
import { useActingPartyId } from '../session/SessionProvider.js';
import { useTranslation } from '../i18n/Provider.js';
import { useTabs } from '../ui/Tabs.js';
import { formatDateTime } from '../ui/Time.js';
import { spanBetween } from '../journeys/parts.js';
import { Button, Detail, LinkButton, Notice, PageHeader, Tag } from '../ui/Primitives.js';

/** One step of the setup that ended with warnings, and what it warned of. */
export interface WarnedStep {
    readonly id: string;
    /** The name the engine knows the step by, which a re-run names. */
    readonly name: string;
    readonly label: string;
    readonly warnings: readonly string[];
}

/**
 * The steps of a run that ended with warnings, in the order the run took them.
 *
 * A warning is a log line at warn or error level. A step that ended with
 * warnings but logged none still counts, because its status is the fact.
 */
export function warnedSteps(progress: WorkflowProgress): WarnedStep[] {
    return progress.steps
        .filter((step) => step.status === 'completed_with_warnings')
        .sort((a, b) => a.step_index - b.step_index)
        .map((step) => ({
            id: step.id,
            name: step.name,
            label: step.label !== '' ? step.label : step.name,
            warnings: [
                ...new Set(
                    step.log
                        .filter((entry) => entry.level === 'warn' || entry.level === 'error')
                        .map((entry) => entry.message),
                ),
            ],
        }));
}

/**
 * One instant the wire states, or nothing when it states none this build can read.
 *
 * A step that states no start is a step with no duration, not a fault of the
 * report: the read is a boundary, so a value the reader cannot take is spent
 * here rather than thrown at a page.
 */
function instantOf(at: string | null): number | null {
    if (at === null || at === '') {
        return null;
    }
    try {
        return fromWireTimestamp(at as WireTimestamp).getTime();
    } catch {
        return null;
    }
}

/** The moment of an instant, or nothing. */
function dateOf(at: number | null): Date | null {
    return at === null ? null : new Date(at);
}

/** One step of a run, as the whole-run tab draws it. */
export interface RunStep {
    readonly id: string;
    /** The name the engine knows the step by, which a re-run names. */
    readonly name: string;
    /** Where the step sits in the run, counting from one, as a report numbers it. */
    readonly index: number;
    readonly label: string;
    readonly description: string;
    readonly status: string;
    readonly error: string;
    /** How long the step took, empty until it has started and finished. */
    readonly took: string;
    readonly warnings: readonly string[];
    /**
     * Whether the page may run this step again.
     *
     * A step that ended with warnings is re-run to finish the work it skipped. A
     * step that failed is re-run to resume the run, which is what the engine
     * stops on.
     */
    readonly rerunnable: boolean;
}

/**
 * The steps of a run, in the order the run took them, clean ones included.
 *
 * A run a person is reading is stated whole: a step that ended clean is what the
 * run did, and only the steps that warned are a list of what to re-run. Each
 * step's warnings are its warn and error lines, once each, in the order logged.
 */
export function allSteps(progress: WorkflowProgress): RunStep[] {
    return [...progress.steps]
        .sort((a, b) => a.step_index - b.step_index)
        .map((step, index) => ({
            id: step.id,
            name: step.name,
            index: index + 1,
            label: step.label !== '' ? step.label : step.name,
            description: step.description,
            status: step.status,
            error: step.error,
            took: spanBetween(
                dateOf(instantOf(step.started_at ?? step.created_at)),
                dateOf(instantOf(step.completed_at)),
            ),
            warnings: [
                ...new Set(
                    step.log
                        .filter((entry) => entry.level === 'warn' || entry.level === 'error')
                        .map((entry) => entry.message),
                ),
            ],
            rerunnable: step.status === 'completed_with_warnings' || step.status === 'failed',
        }));
}

/** What a run states about itself, above the steps it took. */
export interface RunOutcome {
    /** The state the run reached, in the engine's own words. */
    readonly status: string;
    readonly error: string;
    /** When the run's first step started, empty when no step started. */
    readonly startedAt: string;
    /** When the run's last step finished, empty while any step is unfinished. */
    readonly finishedAt: string;
    /** How long the run took, empty until it has started and every step is finished. */
    readonly took: string;
    readonly done: number;
    readonly warned: number;
    readonly failed: number;
    readonly steps: number;
}

/** The states a run is still working through, which a page polls while it sees one. */
const OPEN_RUN = new Set(['', 'pending', 'in_progress', 'compensating']);

/**
 * The run's own account of itself, read from the steps it took.
 *
 * The times are the steps' own: a run starts when its first step does and ends
 * when its last one does, so a finished run states the time it took rather than
 * the time since it started.
 */
export function outcomeOf(progress: WorkflowProgress): RunOutcome {
    const instants = (
        pick: (step: WorkflowProgress['steps'][number]) => string | null,
    ): { at: number; wire: string }[] =>
        progress.steps.flatMap((step) => {
            const wire = pick(step);
            const at = instantOf(wire);
            return at === null ? [] : [{ at, wire: wire ?? '' }];
        });
    const earliest = (
        found: { at: number; wire: string }[],
    ): { at: number; wire: string } | null =>
        found.length === 0
            ? null
            : found.reduce((left, right) => (right.at < left.at ? right : left));
    const latest = (found: { at: number; wire: string }[]): { at: number; wire: string } | null =>
        found.length === 0
            ? null
            : found.reduce((left, right) => (right.at > left.at ? right : left));

    const first = earliest(instants((step) => step.started_at ?? step.created_at));
    // A run states its finish only once it has settled: a run still working
    // through its steps has an end to come, and the last step's end would read
    // as a run that finished early.
    const settled = !OPEN_RUN.has(progress.status);
    const last = settled ? latest(instants((step) => step.completed_at)) : null;
    return {
        status: progress.status,
        error: progress.error,
        startedAt: first?.wire ?? '',
        finishedAt: last?.wire ?? '',
        took: spanBetween(
            first === null ? null : new Date(first.at),
            last === null ? null : new Date(last.at),
        ),
        done: progress.steps.filter((step) => step.status === 'completed').length,
        warned: progress.steps.filter((step) => step.status === 'completed_with_warnings').length,
        failed: progress.steps.filter((step) => step.status === 'failed').length,
        steps: progress.steps.length,
    };
}

/** One product type a step's book was offered and did not book, and why. */
export interface BookLeftOut {
    readonly type: string;
    readonly reason: string;
}

/** What one book a step wrote received, and what it was not given. */
export interface BookPopulation {
    /** The id the step stated, which is the one thing that tells two books apart. */
    readonly id: string;
    readonly book: string;
    readonly planned: number;
    readonly written: number;
    readonly alreadyPresent: number;
    readonly leftOut: readonly BookLeftOut[];
}

/** What one step of a run stated about the books it wrote. */
export interface StepPopulation {
    readonly id: string;
    readonly label: string;
    readonly books: readonly BookPopulation[];
}

/*
 * The answer a generate_trades step states: one entry per book it wrote.
 *
 * The payload belongs to the step's kind and travels as the step's own
 * `result_json`, so its shape is read here rather than in the workflow's wire
 * types, which carry the answer without reading it.
 */
const typePopulationSchema = z.object({
    trade_type_code: z.string().default(''),
    planned: z.number().int().default(0),
    reason: z.string().default(''),
});

const bookPopulationSchema = z.object({
    book_id: z.string().default(''),
    book: z.string().default(''),
    planned: z.number().int().default(0),
    written: z.number().int().default(0),
    already_present: z.number().int().default(0),
    types: z.array(typePopulationSchema).default([]),
});

const stepAnswerSchema = z.object({
    books: z.array(bookPopulationSchema).default([]),
});

/**
 * The steps of a run whose answer names books, with each book's counts and the
 * types it did not book.
 *
 * A step's answer is its kind's, so this reads the one shape it understands and
 * leaves every other step's answer alone: a step that states no books draws
 * nothing. A book that booked nothing keeps its entry, because the reason it
 * booked nothing is the answer a reader came for.
 */
export function stepPopulations(progress: WorkflowProgress): StepPopulation[] {
    const populations: StepPopulation[] = [];
    for (const step of [...progress.steps].sort((a, b) => a.step_index - b.step_index)) {
        if (step.result_json === '') continue;
        let answer: unknown;
        try {
            answer = JSON.parse(step.result_json);
        } catch {
            continue;
        }
        const stated = stepAnswerSchema.safeParse(answer);
        if (!stated.success || stated.data.books.length === 0) continue;
        populations.push({
            id: step.id,
            label: step.label !== '' ? step.label : step.name,
            books: stated.data.books.map((book) => ({
                id: book.book_id,
                book: book.book !== '' ? book.book : book.book_id,
                planned: book.planned,
                written: book.written,
                alreadyPresent: book.already_present,
                leftOut: book.types
                    .filter((type) => type.planned === 0 && type.reason !== '')
                    .map((type) => ({ type: type.trade_type_code, reason: type.reason })),
            })),
        });
    }
    return populations;
}

const DISMISSED_KEY = 'ores.setupReport.dismissed';

function readDismissed(): string {
    try {
        return window.localStorage.getItem(DISMISSED_KEY) ?? '';
    } catch {
        return '';
    }
}

function writeDismissed(instanceId: string): void {
    try {
        window.localStorage.setItem(DISMISSED_KEY, instanceId);
    } catch {
        // A browser that keeps nothing shows the notice again next time.
    }
}

/**
 * The tenant's setup run and the steps of it that ended with warnings.
 *
 * Only the tenant's administrator can read the run. Anyone else gets an error,
 * which reads as no report rather than as a failure on every screen.
 */
function useSetupReport() {
    /*
     * The read is made for the party the person acts in, and waits for one: the
     * deployment answers `unauthorized` to a session that has chosen no party,
     * and a shell that asks early would carry that refusal for its whole life.
     */
    const partyId = useActingPartyId();
    const run = useQuery({
        queryKey: ['tenant-setup-run', partyId ?? ''],
        queryFn: () => api.tenantSetupRun(),
        enabled: partyId !== undefined,
        retry: 1,
        staleTime: 5 * 60_000,
    });
    const instanceId = run.data?.instanceId ?? '';
    const progress = useQuery({
        queryKey: ['setup-report', instanceId],
        queryFn: () => api.provisionTenantProgress(instanceId),
        enabled: instanceId !== '',
        retry: false,
        staleTime: 5 * 60_000,
        // A run a person is watching is asked about again until it settles, which
        // is what the report's own steps and times are read from.
        refetchInterval: (query) => (OPEN_RUN.has(query.state.data?.status ?? '') ? 3_000 : false),
    });
    return {
        instanceId,
        unavailable: run.isError || progress.isError,
        loading: run.isPending || (instanceId !== '' && progress.isPending),
        steps: progress.data === undefined ? [] : warnedSteps(progress.data),
        all: progress.data === undefined ? [] : allSteps(progress.data),
        populations: progress.data === undefined ? [] : stepPopulations(progress.data),
        outcome: progress.data === undefined ? undefined : outcomeOf(progress.data),
    };
}

/**
 * Says, on every screen, that the tenant's setup left work undone, until the
 * person dismisses it for that run.
 */
export function SetupReportNotice(): ReactNode {
    const { t } = useTranslation();
    const { pathname } = useLocation();
    const report = useSetupReport();
    const [dismissed, setDismissed] = useState(readDismissed);
    // The dashboard states the same thing without a dismissal, so the notice
    // stands aside there and the two do not draw one warning twice.
    if (pathname === '/' || report.steps.length === 0 || dismissed === report.instanceId) {
        return null;
    }
    return (
        <Notice tone="warn">
            <span className="block">
                {t('journey.tenantSetup.report.notice', { count: report.steps.length })}
            </span>
            <span className="mt-2 flex gap-2">
                <LinkButton to="/setup-report" size="sm" variant="secondary">
                    {t('journey.tenantSetup.report.read')}
                </LinkButton>
                <Button
                    size="sm"
                    variant="ghost"
                    onClick={() => {
                        writeDismissed(report.instanceId);
                        setDismissed(report.instanceId);
                    }}
                >
                    {t('journey.tenantSetup.report.dismiss')}
                </Button>
            </span>
        </Notice>
    );
}

/**
 * Says on the tenant's dashboard that its setup left work undone, for as long
 * as any step stands with warnings. Unlike the notice it cannot be dismissed:
 * it goes when a re-run leaves no step with warnings.
 */
export function SetupWarningsAlert(): ReactNode {
    const { t } = useTranslation();
    const report = useSetupReport();
    if (report.steps.length === 0) return null;
    return (
        <Notice tone="warn">
            <span className="block">
                {t('journey.tenantSetup.report.alert', { count: report.steps.length })}
            </span>
            <span className="mt-2 flex">
                <LinkButton to="/setup-report" size="sm" variant="secondary">
                    {t('journey.tenantSetup.report.read')}
                </LinkButton>
            </span>
        </Notice>
    );
}

/**
 * What the setup produced, book by book: the counts each book received, and the
 * product types it was offered and did not book, with the reason.
 *
 * A book states its counts shut, so a person can read the whole population of
 * every book without scrolling through the reasons, and opens a book to read why
 * the rest was not booked. A book that booked nothing is drawn like any other,
 * because the reason it booked nothing is the answer the tab exists for.
 */
export function Populations({ populations }: { readonly populations: readonly StepPopulation[] }) {
    const { t, text } = useTranslation();
    return (
        <div className="space-y-6">
            <p className="text-sm text-ink-muted">
                {t('journey.tenantSetup.report.populationLead')}
            </p>
            {populations.map((step) => (
                <RepeatedBooks step={step} />
            ))}
        </div>
    );
}

/** One step's books, each told apart from a book of the same name beside it. */
function RepeatedBooks({ step }: { readonly step: StepPopulation }): ReactNode {
    const { text } = useTranslation();
    const named = new Map<string, number>();
    for (const book of step.books) {
        named.set(book.book, (named.get(book.book) ?? 0) + 1);
    }
    return (
        <section>
            <h2 className="mb-2 text-sm font-semibold">{text(step.label)}</h2>
            <ul className="space-y-2">
                {step.books.map((book) => (
                    <li key={book.id}>
                        <BookProduction book={book} repeated={(named.get(book.book) ?? 0) > 1} />
                    </li>
                ))}
            </ul>
        </section>
    );
}

/**
 * One book of the population, shut on its counts.
 *
 * A book the run booked everything for has nothing to open, so it states its
 * counts as a line and draws no fold: a fold that opens on nothing reads as a
 * fault. A book that lost types opens on them, each with the reason recorded.
 */
function BookProduction({
    book,
    repeated,
}: {
    readonly book: BookPopulation;
    /** Whether the step wrote another book of the same name, so the id is stated too. */
    readonly repeated: boolean;
}): ReactNode {
    const { t, plural, text } = useTranslation();
    const counts = t('journey.tenantSetup.report.populationBook', {
        book: repeated ? `${text(book.book)} · ${book.id.slice(0, 8)}` : text(book.book),
        written: book.written,
        present: book.alreadyPresent,
        planned: book.planned,
    });
    if (book.leftOut.length === 0) {
        return <p className="text-sm">{counts}</p>;
    }
    return (
        <details className="rounded-md border border-line">
            <summary className="flex cursor-pointer flex-wrap items-center gap-2 px-3 py-2">
                <span className="text-sm">{counts}</span>
                <Tag small tone="warn">
                    {plural(
                        'journey.tenantSetup.report.populationLeftOutCount',
                        book.leftOut.length,
                    )}
                </Tag>
            </summary>
            <ul className="space-y-1 border-t border-line px-3 py-2 text-sm text-ink-muted">
                {book.leftOut.map((left) => (
                    <li key={left.type} className="break-words">
                        {t('journey.tenantSetup.report.populationLeftOut', {
                            type: text(left.type),
                            reason: text(left.reason),
                        })}
                    </li>
                ))}
            </ul>
        </details>
    );
}

/** How a step's state is coloured, so a failed step reads as failed at a glance. */
const STEP_TONE: Record<string, 'up' | 'warn' | 'down' | 'accent' | 'muted'> = {
    pending: 'muted',
    in_progress: 'accent',
    compensating: 'accent',
    completed: 'up',
    completed_with_warnings: 'warn',
    failed: 'down',
    compensated: 'muted',
};

/** The word each state is read as. */
const STEP_WORD: Record<string, string> = {
    pending: 'pending',
    in_progress: 'inProgress',
    compensating: 'compensating',
    completed: 'completed',
    completed_with_warnings: 'completedWithWarnings',
    failed: 'failed',
    compensated: 'compensated',
};

/**
 * What the run states about itself, above the steps: the state it reached, when
 * it started and finished, how long it took, and how many steps ended each way.
 *
 * This is the run's own account and not a second list of its steps: the numbers
 * are read from those steps, so the two cannot disagree.
 */
export function RunMasthead({ outcome }: { readonly outcome: RunOutcome }): ReactNode {
    const { t, language, text } = useTranslation();
    const absent = '—';
    return (
        <div className="card p-6">
            <div className="mb-4 flex flex-wrap items-center gap-3">
                <Tag tone={STEP_TONE[outcome.status] ?? 'neutral'}>
                    {t(
                        `journey.tenantSetup.report.stepState.${
                            STEP_WORD[outcome.status] ?? 'unknown'
                        }`,
                    )}
                </Tag>
                <span className="text-sm text-ink-muted">
                    {t('journey.tenantSetup.report.tally', {
                        steps: outcome.steps,
                        done: outcome.done,
                        warned: outcome.warned,
                        failed: outcome.failed,
                    })}
                </span>
            </div>
            <dl className="grid gap-4 sm:grid-cols-3">
                <Detail
                    label={t('journey.tenantSetup.report.started')}
                    value={
                        outcome.startedAt === ''
                            ? absent
                            : formatDateTime(outcome.startedAt, language)
                    }
                />
                <Detail
                    label={t('journey.tenantSetup.report.finished')}
                    value={
                        outcome.finishedAt === ''
                            ? absent
                            : formatDateTime(outcome.finishedAt, language)
                    }
                />
                <Detail
                    label={t('journey.tenantSetup.report.took')}
                    value={outcome.took === '' ? absent : outcome.took}
                />
            </dl>
            {outcome.error !== '' && (
                <p className="mt-3 break-words text-sm text-down">{text(outcome.error)}</p>
            )}
        </div>
    );
}

/**
 * Every step the run took, in order, with the state each reached.
 *
 * A step that ended clean is stated as plainly as one that warned: the tab says
 * what the run did, and only the steps with remarks open on them. The steps that
 * ended with warnings are the ones that can be run again, so they are the ones
 * that carry the action.
 */
export function RunSteps({
    steps,
    onRerun,
}: {
    readonly steps: readonly RunStep[];
    readonly onRerun: (step: RunStep) => void;
}): ReactNode {
    const { t, plural, text } = useTranslation();
    return (
        <ul className="card divide-y divide-line p-0">
            {steps.map((step) => (
                <li key={step.id} className="p-4">
                    <div className="flex items-start justify-between gap-4">
                        <div className="min-w-0">
                            <h2 className="text-sm font-semibold">
                                <span className="mr-2 tabular-nums text-ink-faint">
                                    {step.index}.
                                </span>
                                {text(step.label)}
                                {step.took !== '' && (
                                    <span className="ml-2 text-xs tabular-nums text-ink-faint">
                                        {step.took}
                                    </span>
                                )}
                            </h2>
                            {step.description !== '' && (
                                <p className="mt-0.5 text-xs text-ink-faint">
                                    {text(step.description)}
                                </p>
                            )}
                        </div>
                        <div className="flex shrink-0 items-center gap-2">
                            <Tag tone={STEP_TONE[step.status] ?? 'neutral'}>
                                {t(
                                    `journey.tenantSetup.report.stepState.${STEP_WORD[step.status] ?? 'unknown'}`,
                                )}
                            </Tag>
                            {step.rerunnable && (
                                <Button size="sm" variant="secondary" onClick={() => onRerun(step)}>
                                    {t('journey.tenantSetup.report.rerun')}
                                </Button>
                            )}
                        </div>
                    </div>
                    {step.error !== '' && (
                        <p className="mt-2 break-words text-sm text-down">{text(step.error)}</p>
                    )}
                    {step.warnings.length > 0 && (
                        <details className="mt-2 text-sm">
                            <summary className="cursor-pointer text-ink-muted">
                                {plural(
                                    'journey.tenantSetup.report.warningCount',
                                    step.warnings.length,
                                )}
                            </summary>
                            <ul className="mt-2 space-y-1">
                                {step.warnings.map((warning, index) => (
                                    <li key={index} className="break-words">
                                        {text(warning)}
                                    </li>
                                ))}
                            </ul>
                        </details>
                    )}
                </li>
            ))}
        </ul>
    );
}

/**
 * The tenant's setup run as two tabs: the run whole, and what it produced.
 *
 * The run tab states every step and then the run itself, which is mounted afresh
 * after a re-run because it stops asking once a run is settled. The produced tab
 * states the population each step wrote, book by book, shut on the counts.
 */
export function SetupReportPage(): ReactNode {
    const { t, text } = useTranslation();
    const report = useSetupReport();
    const queryClient = useQueryClient();
    const [note, setNote] = useState<string>();
    const { tab, bar } = useTabs({
        label: t('journey.tenantSetup.report.title'),
        tabs: ['run', 'produced'],
        titleOf: (name) =>
            name === 'run'
                ? t('journey.tenantSetup.report.run')
                : t('journey.tenantSetup.report.populationTitle'),
    });

    const rerun = async (step: RunStep): Promise<void> => {
        setNote(undefined);
        try {
            const answer = await api.retryProvisionTenant(report.instanceId, step.name);
            setNote(
                answer.success
                    ? t('journey.tenantSetup.report.rerunning', { step: text(step.label) })
                    : answer.message,
            );
            if (answer.success) {
                // A refresh that fails is not a re-run that failed, so it is left
                // to the report rather than to this note.
                void queryClient.invalidateQueries({ queryKey: ['setup-report'] });
            }
        } catch (error) {
            setNote(error instanceof Error ? error.message : String(error));
        }
    };

    return (
        <div>
            <PageHeader
                title={t('journey.tenantSetup.report.title')}
                description={t('journey.tenantSetup.report.lead')}
            />
            {note !== undefined && (
                <div className="mb-4">
                    <Notice tone="info">{note}</Notice>
                </div>
            )}
            {bar}
            {report.unavailable ? (
                <Notice tone="info">{t('journey.tenantSetup.report.unavailable')}</Notice>
            ) : report.loading ? (
                <p className="text-sm text-ink-muted">{t('common.loading')}</p>
            ) : tab === 'run' ? (
                <div className="space-y-6">
                    {report.outcome !== undefined && <RunMasthead outcome={report.outcome} />}
                    {report.steps.length === 0 && (
                        <Notice tone="success">{t('journey.tenantSetup.report.none')}</Notice>
                    )}
                    {report.all.length === 0 ? (
                        <Notice tone="info">{t('journey.tenantSetup.report.noSteps')}</Notice>
                    ) : (
                        <RunSteps steps={report.all} onRerun={(step) => void rerun(step)} />
                    )}
                </div>
            ) : report.populations.length === 0 ? (
                <Notice tone="info">{t('journey.tenantSetup.report.producedNone')}</Notice>
            ) : (
                <Populations populations={report.populations} />
            )}
        </div>
    );
}
