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

import { useMutation, useQuery } from '@tanstack/react-query';
import { useState, type ReactNode } from 'react';
import { Link, useNavigate, useParams, useSearchParams } from 'react-router';
import type { BundlePublishPlanEntry } from '@ores/wire-protocol/generated/dq/protocol/bundle_publish_plan_protocol';
import type { WorkflowProgress } from '@ores/wire-protocol/browser';
import type { DatasetPublication } from '@ores/wire-protocol/generated/dq/protocol/dataset_publications_protocol';
import { RunStep } from '../journeys/parts.js';
import {
    inTheRun,
    publishBundle,
    readBundlePublishPlan,
    readBundleRoster,
    readPublicationRuns,
    readRunProgress,
    readRunPublications,
    reasonOf,
    type PublishMode,
} from '../api/dq.js';
import { matchesFilter } from './filter.js';
import { RunReceipt } from './RunReceipt.js';
import { REASON_KEY } from './readiness.js';
import { useHeld } from '../access/holds.js';
import { PERMISSION } from '../access/permissions.js';
import { useTranslation } from '../i18n/Provider.js';
import { useSession } from '../session/SessionProvider.js';
import { coveragePath, publicationRunPath } from '../shell/paths.js';
import { AreaTrail } from '../shell/AreaTrail.js';
import { ScreenFrame } from '../shell/ScreenFrame.js';
import { Button, Fact, Notice, PageHeader, Tag } from '../ui/Primitives.js';

/**
 * Publishing a bundle, as the run a person reads before it happens.
 *
 * The screen is the prototype's five steps on one rail: what the bundle carries,
 * the choices, whether each dataset can run, the run itself, and the receipt the
 * run left in the log. The steps move forwards only, as a run does, and the
 * address carries the step, the choices and the instance, so a link reopens the
 * screen where it was.
 *
 * Two things the screen states and does not decide: the target tenant, which the
 * bundle's level decides, and the order, which the dependency closure decides.
 * Both are drawn as text because a control would offer a person a choice the
 * model does not have.
 */

/** The steps of the rail, in the order a run walks them. */
const STEPS = ['contents', 'options', 'readiness', 'run', 'receipt'] as const;

type StepName = (typeof STEPS)[number];

/** The modes a publish may state, in the order the options step offers them. */
const MODES: readonly PublishMode[] = ['upsert', 'insert_only', 'replace_all'];

/** The statuses of a run that has not settled. */
const OPEN_RUN = new Set(['', 'pending', 'in_progress', 'compensating']);

/** A step named in the address, or the first one. */
function stepOf(value: string | null): StepName {
    return STEPS.find((step) => step === value) ?? 'contents';
}

/** The mode named in the address, or the one a publish defaults to. */
function modeOf(value: string | null, fallback: PublishMode = 'upsert'): PublishMode {
    return MODES.find((mode) => mode === value) ?? fallback;
}

/** The optional members named in the address. */
function codesOf(value: string | null): readonly string[] {
    return value === null || value === ''
        ? []
        : value
              .split(',')
              .map((code) => code.trim())
              .filter((code) => code !== '');
}

export function PublishBundlePage(): ReactNode {
    const { t } = useTranslation();
    const { code = '' } = useParams();
    const [params, setParams] = useSearchParams();
    const navigate = useNavigate();
    const session = useSession();
    const [refusal, setRefusal] = useState('');
    const [text, setText] = useState('');

    const step = stepOf(params.get('step'));
    const mode = modeOf(params.get('mode'));
    const optedIn = codesOf(params.get('opted_in'));
    const instanceId = params.get('instance') ?? '';
    const username = session.state.status === 'authenticated' ? session.state.session.username : '';
    const tenantName =
        session.state.status === 'authenticated' ? session.state.session.tenantName : '';

    const roster = useQuery({ queryKey: ['dq-roster', ''], queryFn: () => readBundleRoster() });
    const bundle = roster.data?.find((one) => one.code === code);
    const plan = useQuery({
        queryKey: ['dq-plan', code, optedIn.join(',')],
        queryFn: () => readBundlePublishPlan(code, optedIn),
        enabled: code !== '',
    });
    const progress = useQuery({
        queryKey: ['dq-run', instanceId],
        queryFn: () => readRunProgress(instanceId),
        enabled: instanceId !== '',
        refetchInterval: (query) => (OPEN_RUN.has(query.state.data?.status ?? '') ? 2_000 : false),
    });
    // The run's own publisher and mode, read from the log the run writes: a link
    // that reopens the run must name the person who ran it, not the person who
    // opened the link.
    const runFacts = useQuery({
        queryKey: ['dq-run-of', instanceId],
        queryFn: () => readPublicationRuns(1, 0, instanceId),
        enabled: instanceId !== '',
    });
    const logged = runFacts.data?.runs.find((one) => one.instance_id === instanceId);
    const receipt = useQuery({
        queryKey: ['dq-receipt', instanceId],
        queryFn: () => readRunPublications(instanceId),
        enabled: instanceId !== '',
        refetchInterval: (query) => (OPEN_RUN.has(progress.data?.status ?? '') ? 2_000 : false),
    });

    const publish = useMutation({
        mutationFn: () => publishBundle({ bundleCode: code, mode, publishedBy: username, optedIn }),
        onSuccess: (answer) => {
            if (!answer.success) {
                setRefusal(answer.error_message);
                return;
            }
            setRefusal('');
            // The run is followed by the instance it answered, which is the only
            // way back to it: nothing else names the run.
            setParams({
                step: 'run',
                mode,
                opted_in: optedIn.join(','),
                instance: answer.instance_id,
            });
        },
        onError: (error: Error) => {
            setRefusal(error.message);
        },
    });

    const go = (next: StepName): void => {
        setParams({ step: next, mode, opted_in: optedIn.join(','), instance: instanceId });
    };

    /*
     * A second run is a new run, so the rail starts with nothing of the first
     * one: the step, the mode and the choices go back to their defaults, and the
     * instance that named the first run goes with them. A receipt is reached by
     * the address or by the run that wrote it, never by a leftover.
     */
    const restart = (): void => {
        setParams({ step: 'contents' });
    };

    const chooseMode = (chosen: PublishMode): void => {
        setParams({
            step: 'options',
            mode: chosen,
            opted_in: optedIn.join(','),
            instance: instanceId,
        });
    };

    const toggleOptional = (datasetCode: string): void => {
        const next = optedIn.includes(datasetCode)
            ? optedIn.filter((one) => one !== datasetCode)
            : [...optedIn, datasetCode];
        setParams({ step: 'options', mode, opted_in: next.join(','), instance: instanceId });
    };

    const trail = <AreaTrail area="dq" screen={t('dq.publish.title', { bundle: code })} />;

    if (plan.isError) {
        return (
            <ScreenFrame
                trail={trail}
                title={t('dq.publish.title', { bundle: code })}
                description={t('dq.publish.lead')}
            >
                <Notice tone="error">{plan.error.message}</Notice>
            </ScreenFrame>
        );
    }
    if (plan.data === undefined) {
        return (
            <ScreenFrame
                trail={trail}
                title={t('dq.publish.title', { bundle: code })}
                description={t('dq.publish.lead')}
            >
                <p className="text-sm text-ink-muted">{t('common.loading')}</p>
            </ScreenFrame>
        );
    }

    const entries = plan.data.entries;
    const run = inTheRun(plan.data);
    const leftOut = entries.filter((entry) => !entry.in_run);
    /*
     * Whether the bundle's level admits this tenant as a publisher, as the roster
     * states it. A screen that let a person read the whole run and only then be
     * refused would spend their time on an operation that cannot happen; the
     * refusal is named where the operation is offered.
     */
    const mayPublish = bundle?.caller_may_publish === true;
    const mayWrite = useHeld()(PERMISSION.dqDatasetsWrite);

    /*
     * The filter narrows the tables and never the run: a dataset hidden by it is
     * still published, and its position is still the position the run gives it, so
     * filtering cannot make a screen say a run is six datasets long when it is
     * twenty-eight.
     */
    const shown = entries.filter((entry) =>
        matchesFilter(
            [entry.dataset_code, entry.dataset_name, entry.artefact_type, entry.target_subject],
            text,
        ),
    );
    const settled = !OPEN_RUN.has(progress.data?.status ?? '');
    const title = t('dq.publish.title', { bundle: code });

    return (
        <div className="space-y-4">
            <div>
                {trail}
                <PageHeader
                    title={title}
                    description={t('dq.publish.lead')}
                    actions={
                        <Button variant="ghost" size="sm" onClick={() => navigate(coveragePath())}>
                            {t('dq.publish.back')}
                        </Button>
                    }
                />
            </div>

            <Rail step={step} />

            {step === 'contents' || step === 'readiness' ? (
                <input
                    type="search"
                    value={text}
                    aria-label={t('dq.publish.filterDatasets')}
                    placeholder={t('dq.publish.filterDatasets')}
                    onChange={(event) => setText(event.target.value)}
                    className="w-full rounded-md border border-line bg-surface-raised px-3 py-1.5 text-sm"
                />
            ) : null}

            <section className="overflow-hidden rounded-md border border-line">
                <div className="space-y-4 px-4 py-4">
                    {step === 'contents' ? (
                        <Contents
                            bundleName={bundle?.name ?? ''}
                            level={plan.data.level}
                            entries={entries}
                            shown={shown}
                            runCount={run.length}
                            tenantName={tenantName}
                            username={username}
                        />
                    ) : null}
                    {step === 'options' ? (
                        <Options
                            level={plan.data.level}
                            runCount={run.length}
                            entries={entries}
                            mode={mode}
                            onMode={chooseMode}
                            optedIn={optedIn}
                            onToggle={toggleOptional}
                            tenantName={tenantName}
                        />
                    ) : null}
                    {step === 'readiness' ? (
                        <Readiness entries={entries} shown={shown} runCount={run.length} />
                    ) : null}
                    {step === 'run' ? (
                        <Run
                            instanceId={instanceId}
                            startedBy={logged?.published_by || username}
                            mode={modeOf(logged?.mode ?? null, mode)}
                            progress={progress.data}
                            failure={progress.isError ? progress.error.message : ''}
                        />
                    ) : null}
                    {step === 'receipt' ? (
                        <Receipt
                            instanceId={instanceId}
                            rows={receipt.data ?? []}
                            failure={receipt.isError ? receipt.error.message : ''}
                            loading={receipt.isPending}
                        />
                    ) : null}
                </div>

                {refusal !== '' ? (
                    <div className="px-4 pb-4">
                        <Notice tone="error">{refusal}</Notice>
                    </div>
                ) : null}

                {bundle?.caller_may_publish === false ? (
                    <div className="px-4 pb-4">
                        <Notice tone="warn">
                            {t('dq.publish.notPublishable', { tenant: tenantName })}
                        </Notice>
                    </div>
                ) : null}

                <Foot
                    step={step}
                    canPublish={run.length > 0}
                    mayPublish={mayPublish && mayWrite}
                    publishing={publish.isPending}
                    settled={settled}
                    onPublish={() => publish.mutate()}
                    onNext={go}
                    onRestart={restart}
                />
            </section>

            <Notice tone="info">{t('dq.publish.gap')}</Notice>
        </div>
    );
}

/** The five steps, with the one in view marked and the ones before it done. */
function Rail({ step }: { readonly step: StepName }): ReactNode {
    const { t } = useTranslation();
    const current = STEPS.indexOf(step);
    return (
        <ol className="flex flex-wrap gap-x-4 gap-y-1 text-xs">
            {STEPS.map((one, index) => (
                <li
                    key={one}
                    aria-current={index === current ? 'step' : undefined}
                    className={
                        index === current
                            ? 'font-medium text-accent-bright'
                            : index < current
                              ? 'text-ink-muted'
                              : 'text-ink-faint'
                    }
                >
                    <span className="mr-1 font-mono">{index + 1}</span>
                    {t(`dq.publish.steps.${one}`)}
                </li>
            ))}
        </ol>
    );
}

/** One row of the contents table: a dataset of the run, or one it leaves out. */
function PlanRow({ entry }: { readonly entry: BundlePublishPlanEntry }): ReactNode {
    const { t } = useTranslation();
    const reason = reasonOf(entry);
    return (
        <tr className="border-b border-line-subtle last:border-b-0">
            <td className="px-3 py-1.5 text-right font-mono text-xs">
                {entry.position === 0 ? '—' : entry.position}
            </td>
            <td className="px-3 py-1.5">
                <span className="block font-mono text-xs">{entry.dataset_code}</span>
                <span className="block text-xs text-ink-faint">{entry.dataset_name}</span>
            </td>
            <td className="px-3 py-1.5 text-xs text-ink-dim">
                {entry.is_member ? t('dq.publish.member') : t('dq.publish.dependency')}
                {entry.optional ? ` · ${t('dq.publish.optional')}` : ''}
            </td>
            <td className="px-3 py-1.5 text-right font-mono text-xs">
                {entry.staged_count.toLocaleString()}
            </td>
            <td className="px-3 py-1.5 text-xs">
                {entry.in_run ? (
                    <Tag>{t('dq.publish.inRun')}</Tag>
                ) : entry.optional && reason === null ? (
                    <Tag tone="down">{t('dq.publish.notChosen')}</Tag>
                ) : reason === null ? (
                    <Tag tone="down">{t('dq.publish.notInRun')}</Tag>
                ) : (
                    <Tag tone="down">{t(REASON_KEY[reason])}</Tag>
                )}
            </td>
        </tr>
    );
}

function Contents({
    bundleName,
    level,
    entries,
    shown,
    runCount,
    tenantName,
    username,
}: {
    readonly bundleName: string;
    readonly level: string;
    /** Every dataset of the run, which is what the sentence above the table counts. */
    readonly entries: readonly BundlePublishPlanEntry[];
    /** The ones the filter lets through, which are the ones the table draws. */
    readonly shown: readonly BundlePublishPlanEntry[];
    readonly runCount: number;
    readonly tenantName: string;
    readonly username: string;
}): ReactNode {
    const { t } = useTranslation();
    const members = entries.filter((entry) => entry.is_member).length;
    return (
        <>
            <h2 className="text-sm font-medium">{t('dq.publish.contents.title')}</h2>
            <p className="text-sm text-ink-muted">{t('dq.publish.contents.lead')}</p>
            <div className="grid gap-x-8 gap-y-1 text-sm sm:grid-cols-2">
                <Fact label={t('dq.publish.bundle')}>{bundleName}</Fact>
                <Fact label={t('dq.publish.level')}>{level}</Fact>
                <Fact label={t('dq.publish.tenant')}>
                    {t(`dq.publish.tenantOf.${level}`, { tenant: tenantName, person: username })}
                </Fact>
                <Fact label={t('dq.publish.members')}>
                    {t('dq.publish.membersLead', {
                        members: String(members),
                        count: String(entries.length),
                        run: String(runCount),
                    })}
                </Fact>
            </div>
            <table className="w-full text-left text-sm">
                <thead>
                    <tr className="border-b border-line text-xs text-ink-muted">
                        <th className="px-3 py-2 text-right font-medium">
                            {t('dq.publish.position')}
                        </th>
                        <th className="px-3 py-2 font-medium">{t('dq.publish.dataset')}</th>
                        <th className="px-3 py-2 font-medium">{t('dq.publish.membership')}</th>
                        <th className="px-3 py-2 text-right font-medium">
                            {t('dq.publish.staged')}
                        </th>
                        <th className="px-3 py-2 font-medium">{t('dq.publish.state')}</th>
                    </tr>
                </thead>
                <tbody>
                    {shown.length === 0 ? (
                        <tr>
                            <td colSpan={5} className="px-3 py-4 text-sm text-ink-muted">
                                {t('dq.publish.noDatasetMatch')}
                            </td>
                        </tr>
                    ) : (
                        shown.map((entry) => <PlanRow key={entry.dataset_code} entry={entry} />)
                    )}
                </tbody>
            </table>
            <p className="text-xs text-ink-faint">{t('dq.publish.contents.hint')}</p>
        </>
    );
}

function Options({
    level,
    runCount,
    entries,
    mode,
    onMode,
    optedIn,
    onToggle,
    tenantName,
}: {
    readonly level: string;
    readonly runCount: number;
    readonly entries: readonly BundlePublishPlanEntry[];
    readonly mode: PublishMode;
    readonly onMode: (mode: PublishMode) => void;
    readonly optedIn: readonly string[];
    readonly onToggle: (datasetCode: string) => void;
    readonly tenantName: string;
}): ReactNode {
    const { t } = useTranslation();
    const optional = entries.filter((entry) => entry.optional);
    return (
        <>
            <h2 className="text-sm font-medium">{t('dq.publish.options.title')}</h2>
            <p className="text-sm text-ink-muted">{t('dq.publish.options.lead')}</p>
            <div className="grid gap-x-8 gap-y-1 text-sm sm:grid-cols-2">
                <Fact label={t('dq.publish.level')}>{level}</Fact>
                <Fact label={t('dq.publish.tenant')}>
                    {t(`dq.publish.tenantOf.${level}`, { tenant: tenantName })}
                </Fact>
            </div>

            <h3 className="text-xs font-semibold uppercase tracking-wide text-ink-dim">
                {t('dq.publish.options.mode')}
            </h3>
            <div role="radiogroup" aria-label={t('dq.publish.options.mode')} className="space-y-1">
                {MODES.map((one) => (
                    <button
                        key={one}
                        type="button"
                        role="radio"
                        aria-checked={one === mode}
                        onClick={() => onMode(one)}
                        className={
                            one === mode
                                ? 'grid w-full grid-cols-[auto_minmax(0,1fr)] gap-x-2 rounded-md border border-line-strong bg-surface-hover px-3 py-2 text-left'
                                : 'grid w-full grid-cols-[auto_minmax(0,1fr)] gap-x-2 rounded-md border border-transparent px-3 py-2 text-left hover:bg-surface-hover'
                        }
                    >
                        <span aria-hidden>{one === mode ? '●' : '○'}</span>
                        <span>
                            <span className="block text-sm">{t(`dq.publish.mode.${one}`)}</span>
                            <span className="block text-xs text-ink-faint">
                                {t(`dq.publish.mode.${one}.lead`)}
                            </span>
                        </span>
                    </button>
                ))}
            </div>

            <h3 className="text-xs font-semibold uppercase tracking-wide text-ink-dim">
                {t('dq.publish.options.optional')}
            </h3>
            {optional.length === 0 ? (
                <p className="text-sm text-ink-muted">{t('dq.publish.options.noOptional')}</p>
            ) : (
                <div
                    role="group"
                    aria-label={t('dq.publish.options.optional')}
                    className="space-y-1"
                >
                    {optional.map((entry) => (
                        <button
                            key={entry.dataset_code}
                            type="button"
                            role="checkbox"
                            aria-checked={optedIn.includes(entry.dataset_code)}
                            onClick={() => onToggle(entry.dataset_code)}
                            className={
                                optedIn.includes(entry.dataset_code)
                                    ? 'grid w-full grid-cols-[auto_minmax(0,1fr)] gap-x-2 rounded-md border border-line-strong bg-surface-hover px-3 py-2 text-left'
                                    : 'grid w-full grid-cols-[auto_minmax(0,1fr)] gap-x-2 rounded-md border border-transparent px-3 py-2 text-left hover:bg-surface-hover'
                            }
                        >
                            <span aria-hidden>
                                {optedIn.includes(entry.dataset_code) ? '☑' : '☐'}
                            </span>
                            <span>
                                <span className="block font-mono text-xs">
                                    {entry.dataset_code}
                                </span>
                                <span className="block text-xs text-ink-faint">
                                    {entry.staged_count.toLocaleString()}{' '}
                                    {t('dq.publish.options.staged')}
                                </span>
                                {/*
                                 * Skipping is a decision, so each optional member
                                 * states what the decision means: the rows it has
                                 * staged are published to nothing.
                                 */}
                                <span className="block text-xs text-ink-faint">
                                    {t('dq.publish.options.skipMeans', {
                                        subject:
                                            entry.target_subject === ''
                                                ? t('dq.publish.options.noSubject')
                                                : entry.target_subject,
                                    })}
                                </span>
                            </span>
                        </button>
                    ))}
                </div>
            )}
            <p className="text-xs text-ink-faint">
                {t('dq.publish.options.hint', { run: String(runCount) })}
            </p>

            <Notice tone="info">
                {t(`dq.publish.options.levelNote.${level}`, { tenant: tenantName })}
            </Notice>
        </>
    );
}

function Readiness({
    entries,
    shown,
    runCount,
}: {
    /** Every dataset of the run, which is what the count below the table states. */
    readonly entries: readonly BundlePublishPlanEntry[];
    /** The ones the filter lets through, which are the ones the table draws. */
    readonly shown: readonly BundlePublishPlanEntry[];
    readonly runCount: number;
}): ReactNode {
    const { t } = useTranslation();
    return (
        <>
            <h2 className="text-sm font-medium">{t('dq.publish.readiness.title')}</h2>
            <p className="text-sm text-ink-muted">{t('dq.publish.readiness.lead')}</p>
            <table className="w-full text-left text-sm">
                <thead>
                    <tr className="border-b border-line text-xs text-ink-muted">
                        <th className="px-3 py-2 text-right font-medium">
                            {t('dq.publish.position')}
                        </th>
                        <th className="px-3 py-2 font-medium">{t('dq.publish.dataset')}</th>
                        <th className="px-3 py-2 text-right font-medium">
                            {t('dq.publish.staged')}
                        </th>
                        <th className="px-3 py-2 font-medium">{t('dq.publish.readiness.state')}</th>
                        <th className="px-3 py-2 font-medium">{t('dq.publish.subject')}</th>
                    </tr>
                </thead>
                <tbody>
                    {shown.length === 0 ? (
                        <tr>
                            <td colSpan={5} className="px-3 py-4 text-sm text-ink-muted">
                                {t('dq.publish.noDatasetMatch')}
                            </td>
                        </tr>
                    ) : null}
                    {shown.map((entry) => {
                        const reason = reasonOf(entry);
                        return (
                            <tr
                                key={entry.dataset_code}
                                className="border-b border-line-subtle last:border-b-0"
                            >
                                <td className="px-3 py-1.5 text-right font-mono text-xs">
                                    {entry.position === 0 ? '—' : entry.position}
                                </td>
                                <td className="px-3 py-1.5 font-mono text-xs">
                                    {entry.dataset_code}
                                </td>
                                <td className="px-3 py-1.5 text-right font-mono text-xs">
                                    {entry.staged_count.toLocaleString()}
                                </td>
                                <td className="px-3 py-1.5 text-xs">
                                    {reason === null ? (
                                        <Tag>{t('dq.coverage.metadataComplete')}</Tag>
                                    ) : (
                                        <Tag tone="down">{t(REASON_KEY[reason])}</Tag>
                                    )}
                                </td>
                                <td className="px-3 py-1.5 font-mono text-[11px] text-ink-faint">
                                    {entry.target_subject}
                                </td>
                            </tr>
                        );
                    })}
                </tbody>
            </table>
            <p className="text-sm text-ink-muted">
                {t('dq.publish.readiness.count', {
                    run: String(runCount),
                    count: String(entries.length),
                })}
            </p>
            <Notice tone="warn">{t('dq.publish.readiness.gap')}</Notice>
        </>
    );
}

function Run({
    instanceId,
    startedBy,
    mode,
    progress,
    failure,
}: {
    readonly instanceId: string;
    readonly startedBy: string;
    readonly mode: PublishMode;
    readonly progress: WorkflowProgress | undefined;
    readonly failure: string;
}): ReactNode {
    const { t } = useTranslation();
    if (instanceId === '') {
        return <Notice tone="info">{t('dq.publish.run.none')}</Notice>;
    }
    const steps = progress?.steps ?? [];
    const halted = steps.find((step) => step.status === 'failed');
    return (
        <>
            <h2 className="text-sm font-medium">{t('dq.publish.run.title')}</h2>
            <p className="text-sm text-ink-muted">{t('dq.publish.run.lead')}</p>
            <div className="grid gap-x-8 gap-y-1 text-sm sm:grid-cols-2">
                <Fact label={t('dq.publish.instance')}>
                    <span className="font-mono text-xs">{instanceId}</span>
                </Fact>
                <Fact label={t('dq.publish.run.startedBy')}>{startedBy}</Fact>
                <Fact label={t('dq.publish.modeLabel')}>{t(`dq.publish.mode.${mode}`)}</Fact>
                <Fact label={t('dq.publish.run.state')}>{progress?.status ?? ''}</Fact>
            </div>
            {failure !== '' ? <Notice tone="error">{failure}</Notice> : null}
            {steps.length === 0 ? (
                <p className="text-sm text-ink-muted">{t('dq.publish.run.waiting')}</p>
            ) : (
                <ul className="space-y-1">
                    {steps.map((step) => (
                        <RunStep key={step.id} step={step} words={(sentence) => sentence} />
                    ))}
                </ul>
            )}
            {halted !== undefined ? (
                <Notice tone="error">{t('dq.publish.run.halted', { dataset: halted.name })}</Notice>
            ) : progress?.status === 'completed' ? (
                <Notice tone="success">{t('dq.publish.run.completed')}</Notice>
            ) : null}
        </>
    );
}

/**
 * The fifth step: what the run wrote, as the run's own page states it.
 *
 * The rows are the log read by the instance the publish answered, drawn by the
 * component the run's page uses, so the end of a rail and the run's record cannot
 * disagree. The step links to that record rather than keeping a copy of it: a run
 * outlives the screen that started it.
 */
function Receipt({
    instanceId,
    rows,
    failure,
    loading,
}: {
    readonly instanceId: string;
    readonly rows: readonly DatasetPublication[];
    readonly failure: string;
    readonly loading: boolean;
}): ReactNode {
    const { t } = useTranslation();
    return (
        <>
            <h2 className="text-sm font-medium">{t('dq.receipt.title')}</h2>
            <p className="text-sm text-ink-muted">{t('dq.receipt.lead')}</p>
            <RunReceipt rows={rows} failure={failure} loading={loading} />
            {instanceId === '' ? null : (
                <p className="text-xs">
                    <Link
                        className="text-accent hover:text-accent-bright"
                        to={publicationRunPath(instanceId)}
                    >
                        {t('dq.publish.openRun')}
                    </Link>
                </p>
            )}
        </>
    );
}

function Foot({
    step,
    canPublish,
    mayPublish,
    publishing,
    settled,
    onPublish,
    onNext,
    onRestart,
}: {
    readonly step: StepName;
    /** Whether the run has a step to start. */
    readonly canPublish: boolean;
    /** Whether this caller may publish at all: the level and the write. */
    readonly mayPublish: boolean;
    readonly publishing: boolean;
    readonly settled: boolean;
    readonly onPublish: () => void;
    readonly onNext: (step: StepName) => void;
    /** Starts a second run, with nothing of the first one left in the address. */
    readonly onRestart: () => void;
}): ReactNode {
    const { t } = useTranslation();
    return (
        <div className="flex items-center justify-end gap-2 border-t border-line-soft px-4 py-3">
            {step === 'contents' ? (
                <Button size="sm" onClick={() => onNext('options')}>
                    {t('dq.publish.continue')}
                </Button>
            ) : null}
            {step === 'options' ? (
                <Button size="sm" onClick={() => onNext('readiness')}>
                    {t('dq.publish.continue')}
                </Button>
            ) : null}
            {step === 'readiness' && mayPublish ? (
                <Button size="sm" disabled={!canPublish || publishing} onClick={onPublish}>
                    {publishing ? t('dq.publish.publishing') : t('dq.publish.publish')}
                </Button>
            ) : null}
            {step === 'run' ? (
                <Button size="sm" disabled={!settled} onClick={() => onNext('receipt')}>
                    {t('dq.publish.readReceipt')}
                </Button>
            ) : null}
            {step === 'receipt' ? (
                <Button size="sm" variant="secondary" onClick={onRestart}>
                    {t('dq.publish.again')}
                </Button>
            ) : null}
        </div>
    );
}
