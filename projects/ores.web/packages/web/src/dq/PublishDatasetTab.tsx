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

import { useMutation, useQuery, useQueryClient } from '@tanstack/react-query';
import { useState, type ReactNode } from 'react';
import { Link, useSearchParams } from 'react-router';
import type { BundleRosterBundle } from '@ores/wire-protocol/generated/dq/protocol/bundle_roster_protocol';
import type { DatasetPreviewResponse } from '@ores/wire-protocol/generated/dq/protocol/dataset_preview_protocol';
import type { DatasetPublication } from '@ores/wire-protocol/generated/dq/protocol/dataset_publications_protocol';
import {
    PUBLISH_MODES,
    publishDataset,
    readArtefactType,
    readRunProgress,
    reasonOf,
    type NotReadyReason,
    type PublishMode,
} from '../api/dq.js';
import { OPEN_RUN, Rail, Run } from './PublishRail.js';
import { RunReceipt } from './RunReceipt.js';
import { OWNER_KEY, REASON_KEY } from './readiness.js';
import { useSession } from '../session/SessionProvider.js';
import { useTranslation } from '../i18n/Provider.js';
import { publicationRunPath } from '../shell/paths.js';
import { Button, Fact, Notice } from '../ui/Primitives.js';

/**
 * Publishing one dataset from the dataset's own page.
 *
 * The destination is the half the model owns and the screen only states: the
 * artefact type names the tables and the subject, and the level of the bundle
 * that carries the dataset names the tenant that receives the rows. A person
 * chooses the mode, because the mode is the only thing that changes what the run
 * does rather than where it does it, and a dataset the model does not decide for
 * is refused here rather than at the end of a run.
 *
 * The rail and the receipt are the bundle publish's own, so a person who has
 * published a bundle reads this screen the way they read that one.
 */

/** The steps of the dataset rail, in the order a run walks them. */
const STEPS = ['destination', 'mode', 'run', 'receipt'] as const;

type StepName = (typeof STEPS)[number];

/** A step named in the address, or the first one. */
function stepOf(value: string | null): StepName {
    return STEPS.find((step) => step === value) ?? 'destination';
}

/** The mode named in the address, or the one a publish defaults to. */
function modeOf(value: string | null): PublishMode {
    return PUBLISH_MODES.find((mode) => mode === value) ?? 'upsert';
}

/**
 * Why this dataset cannot be published from here, in the order the screen
 * refuses it: the receiving tenant first, because a run with no tenant has no
 * destination at all, then the caller the level does not admit, then the facts a
 * publish needs, then the write the person may not hold.
 */
type Block =
    | { readonly kind: 'no bundle' }
    | { readonly kind: 'not admitted' }
    | { readonly kind: 'no permission' }
    | { readonly kind: 'not ready'; readonly reason: NotReadyReason };

function blockOf(preview: DatasetPreviewResponse, mayWrite: boolean): Block | null {
    if (preview.bundle_code === '' || preview.level === '') {
        return { kind: 'no bundle' };
    }
    if (!preview.caller_may_publish) {
        return { kind: 'not admitted' };
    }
    if (!mayWrite) {
        return { kind: 'no permission' };
    }
    const reason = reasonOf(preview);
    return reason === null ? null : { kind: 'not ready', reason };
}

/** The refusal a block reads, in the words the screen that owns the fact uses. */
function blockWords(
    t: (key: string, values?: Record<string, string>) => string,
    preview: DatasetPreviewResponse,
    block: Block,
): string {
    if (block.kind === 'no bundle') {
        return t('dq.dataset.publish.noBundle');
    }
    if (block.kind === 'not admitted') {
        if (preview.level === 'platform' || preview.level === 'world') {
            return t(`dq.dataset.notPublishable.${preview.level}`);
        }
        return t('dq.dataset.publish.noAdmission');
    }
    if (block.kind === 'no permission') {
        return t('dq.dataset.publish.noPermission');
    }
    if (block.reason === 'no staged rows') {
        return t('dq.dataset.publish.noStagedRows');
    }
    return t('dq.dataset.publish.notReady', {
        reason: t(REASON_KEY[block.reason]),
        owner: t(OWNER_KEY[block.reason]),
    });
}

/** The tenant the level decides, which is the system's for a shared dataset. */
function tenantLine(
    t: (key: string, values?: Record<string, string>) => string,
    level: string,
    tenantName: string,
): string {
    if (level === 'platform' || level === 'world') {
        return t(`dq.publish.tenantOf.${level}`);
    }
    if (level === 'tenant') {
        return tenantName === ''
            ? t('dq.dataset.publish.tenantOwn')
            : t('dq.publish.tenantOf.tenant', { tenant: tenantName });
    }
    return t('dq.dataset.publish.tenantUndecided');
}

/** The target tables an artefact type names, as the one comma-separated list it states. */
function tablesOf(targetTable: string | null): readonly string[] {
    return (targetTable ?? '')
        .split(',')
        .map((one) => one.trim())
        .filter((one) => one !== '');
}

/**
 * Whether the run left the target as it found it: every row was already there.
 *
 * The service's own failure is not this: a run that failed says so whatever its
 * counts, because the counts of a halted run are not a statement about the
 * catalogue.
 */
function changedNothing(run: DatasetPublication | undefined): boolean {
    return (
        run !== undefined &&
        run.outcome !== 'failed' &&
        run.records_inserted === 0 &&
        run.records_updated === 0 &&
        run.records_deleted === 0 &&
        run.records_skipped > 0
    );
}

/**
 * Whether the run wrote a correction and left the rest of the catalogue alone.
 *
 * This is the shape a corrected value makes: the row that changed is written, and
 * every other row of the family is skipped because the store already agrees. The
 * skipped count is the evidence that the correction did not disturb anything else,
 * so a run that inserted rows is not this, however few it changed.
 */
function carriedCorrection(run: DatasetPublication | undefined): boolean {
    return (
        run !== undefined &&
        run.outcome !== 'failed' &&
        run.records_updated > 0 &&
        run.records_inserted === 0 &&
        run.records_deleted === 0 &&
        run.records_skipped > 0
    );
}

export function PublishDatasetTab({
    code,
    preview,
    previewFailure,
    bundle,
    runs,
    runsFailure,
    mayWrite,
}: {
    readonly code: string;
    readonly preview: DatasetPreviewResponse | undefined;
    readonly previewFailure: string;
    /** The bundle the roster says carries the dataset, or nothing when none does. */
    readonly bundle: BundleRosterBundle | undefined;
    readonly runs: readonly DatasetPublication[] | undefined;
    readonly runsFailure: string;
    readonly mayWrite: boolean;
}): ReactNode {
    const { t } = useTranslation();
    const session = useSession();
    const [params, setParams] = useSearchParams();
    const queryClient = useQueryClient();
    const [refusal, setRefusal] = useState('');

    const step = stepOf(params.get('step'));
    const mode = modeOf(params.get('mode'));
    const instanceId = params.get('instance') ?? '';
    const username = session.state.status === 'authenticated' ? session.state.session.username : '';
    const tenantName =
        session.state.status === 'authenticated' ? session.state.session.tenantName : '';

    /*
     * The target tables are the artefact type's, and not the preview's: the
     * preview names the staging table and the subject, so the destination's
     * third fact is one read away rather than guessed from the first.
     */
    const typeCode = preview?.artefact_type ?? '';
    const artefactType = useQuery({
        queryKey: ['dq-artefact-type', typeCode],
        queryFn: () => readArtefactType(typeCode),
        enabled: typeCode !== '',
    });
    const progress = useQuery({
        queryKey: ['dq-run', instanceId],
        queryFn: () => readRunProgress(instanceId),
        enabled: instanceId !== '',
        refetchInterval: (query) => (OPEN_RUN.has(query.state.data?.status ?? '') ? 2_000 : false),
    });
    const publish = useMutation({
        mutationFn: () =>
            publishDataset({
                datasetCode: code,
                mode,
                publishedBy: username,
                resolveDependencies: false,
            }),
        onSuccess: (answer) => {
            if (!answer.success) {
                setRefusal(answer.message);
                return;
            }
            setRefusal('');
            // The run is followed by the instance it answered, and its receipt
            // is the newest row of the log this page already reads.
            void queryClient.invalidateQueries({ queryKey: ['dq-publications', code] });
            setParams({ tab: 'publish', step: 'run', mode, instance: answer.instance_id });
        },
        onError: (error: Error) => {
            setRefusal(error.message);
        },
    });

    const go = (next: StepName): void => {
        setParams({ tab: 'publish', step: next, mode, instance: instanceId });
    };

    const restart = (): void => {
        setParams({ tab: 'publish' });
    };

    const chooseMode = (chosen: PublishMode): void => {
        setParams({ tab: 'publish', step: 'mode', mode: chosen });
    };

    if (previewFailure !== '') {
        return <Notice tone="error">{previewFailure}</Notice>;
    }
    if (preview === undefined) {
        return <p className="text-sm text-ink-muted">{t('common.loading')}</p>;
    }

    const block = blockOf(preview, mayWrite);
    const latest = runs?.[0];
    const settled = !OPEN_RUN.has(progress.data?.status ?? '');
    const rail = (
        <Rail steps={STEPS} step={step} labelOf={(one) => t(`dq.dataset.publish.steps.${one}`)} />
    );
    const destination = (
        <Destination
            code={code}
            preview={preview}
            bundle={bundle}
            tenantName={tenantName}
            targetTable={artefactType.data?.target_table ?? null}
            targetsFailed={artefactType.isError ? artefactType.error.message : ''}
            targetsLoading={typeCode !== '' && artefactType.isPending}
        />
    );

    if (block !== null) {
        return (
            <div className="space-y-4">
                {rail}
                <section className="rounded-md border border-line bg-surface-raised">
                    <div className="space-y-4 p-4">
                        {destination}
                        <Notice tone="warn">{blockWords(t, preview, block)}</Notice>
                    </div>
                </section>
            </div>
        );
    }

    return (
        <div className="space-y-4">
            {rail}
            <section className="overflow-hidden rounded-md border border-line">
                <div className="space-y-4 px-4 py-4">
                    {step === 'destination' ? destination : null}
                    {step === 'mode' ? (
                        <>
                            <h2 className="text-sm font-medium">
                                {t('dq.dataset.publish.mode.title')}
                            </h2>
                            <p className="text-sm text-ink-muted">
                                {t('dq.dataset.publish.mode.lead')}
                            </p>
                            <div
                                role="radiogroup"
                                aria-label={t('dq.publish.options.mode')}
                                className="space-y-1"
                            >
                                {PUBLISH_MODES.map((one) => (
                                    <button
                                        key={one}
                                        type="button"
                                        role="radio"
                                        aria-checked={one === mode}
                                        onClick={() => chooseMode(one)}
                                        className={
                                            one === mode
                                                ? 'grid w-full grid-cols-[auto_minmax(0,1fr)] gap-x-2 rounded-md border border-line-strong bg-surface-hover px-3 py-2 text-left'
                                                : 'grid w-full grid-cols-[auto_minmax(0,1fr)] gap-x-2 rounded-md border border-transparent px-3 py-2 text-left hover:bg-surface-hover'
                                        }
                                    >
                                        <span aria-hidden>{one === mode ? '●' : '○'}</span>
                                        <span>
                                            <span className="block text-sm">
                                                {t(`dq.publish.mode.${one}`)}
                                            </span>
                                            <span className="block text-xs text-ink-faint">
                                                {t(`dq.publish.mode.${one}.lead`)}
                                            </span>
                                        </span>
                                    </button>
                                ))}
                            </div>
                            <p className="text-xs text-ink-faint">
                                {t('dq.dataset.publish.mode.hint')}
                            </p>
                        </>
                    ) : null}
                    {step === 'run' ? (
                        <Run
                            instanceId={instanceId}
                            startedBy={latest?.published_by || username}
                            mode={modeOf(latest?.mode ?? null)}
                            progress={progress.data}
                            failure={progress.isError ? progress.error.message : ''}
                        />
                    ) : null}
                    {step === 'receipt' ? (
                        <>
                            <h2 className="text-sm font-medium">{t('dq.receipt.title')}</h2>
                            <p className="text-sm text-ink-muted">
                                {t('dq.dataset.publish.receiptLead')}
                            </p>
                            {changedNothing(latest) ? (
                                <Notice tone="success">
                                    {t('dq.dataset.publish.unchanged', {
                                        count: String(latest?.records_skipped ?? 0),
                                    })}
                                </Notice>
                            ) : null}
                            {carriedCorrection(latest) ? (
                                <Notice tone="success">
                                    {t('dq.dataset.publish.correctionCarried', {
                                        updated: String(latest?.records_updated ?? 0),
                                        skipped: String(latest?.records_skipped ?? 0),
                                    })}
                                </Notice>
                            ) : null}
                            <RunReceipt
                                rows={latest === undefined ? [] : [latest]}
                                failure={runsFailure}
                                loading={runs === undefined && runsFailure === ''}
                            />
                            {latest === undefined || latest.instance_id === '' ? null : (
                                <p className="text-xs">
                                    <Link
                                        className="text-accent hover:text-accent-bright"
                                        to={publicationRunPath(latest.instance_id)}
                                    >
                                        {t('dq.publish.openRun')}
                                    </Link>
                                </p>
                            )}
                        </>
                    ) : null}
                </div>

                {refusal !== '' ? (
                    <div className="px-4 pb-4">
                        <Notice tone="error">{refusal}</Notice>
                    </div>
                ) : null}

                <div className="flex items-center justify-end gap-2 border-t border-line-soft px-4 py-3">
                    {step === 'destination' ? (
                        <Button size="sm" onClick={() => go('mode')}>
                            {t('dq.publish.continue')}
                        </Button>
                    ) : null}
                    {step === 'mode' ? (
                        <Button
                            size="sm"
                            disabled={publish.isPending}
                            onClick={() => publish.mutate()}
                        >
                            {publish.isPending
                                ? t('dq.publish.publishing')
                                : t('dq.publish.publish')}
                        </Button>
                    ) : null}
                    {step === 'run' ? (
                        <Button size="sm" disabled={!settled} onClick={() => go('receipt')}>
                            {t('dq.publish.readReceipt')}
                        </Button>
                    ) : null}
                    {step === 'receipt' ? (
                        <Button size="sm" variant="secondary" onClick={restart}>
                            {t('dq.publish.again')}
                        </Button>
                    ) : null}
                </div>
            </section>
        </div>
    );
}

/**
 * The dataset and its destination, stated and never offered.
 *
 * The staging table and the subject are the preview's; the target tables are the
 * artefact type's; and the tenant is the level's. A person reads the four as
 * facts, because a control over any of them would offer a choice the model does
 * not have.
 */
function Destination({
    code,
    preview,
    bundle,
    tenantName,
    targetTable,
    targetsFailed,
    targetsLoading,
}: {
    readonly code: string;
    readonly preview: DatasetPreviewResponse;
    readonly bundle: BundleRosterBundle | undefined;
    readonly tenantName: string;
    readonly targetTable: string | null;
    readonly targetsFailed: string;
    readonly targetsLoading: boolean;
}): ReactNode {
    const { t } = useTranslation();
    const targets = tablesOf(targetTable);
    const bundleLabel =
        bundle === undefined
            ? preview.bundle_code
            : bundle.name === ''
              ? bundle.code
              : `${bundle.name} (${bundle.code})`;
    return (
        <>
            <h2 className="text-sm font-medium">{t('dq.dataset.publish.title')}</h2>
            <p className="text-sm text-ink-muted">{t('dq.dataset.publish.lead')}</p>
            <div className="grid gap-x-8 gap-y-1 text-sm sm:grid-cols-2">
                <Fact label={t('dq.publish.dataset')}>
                    <span className="font-mono text-xs">{code}</span>
                </Fact>
                <Fact label={t('dq.dataset.artefactType')}>
                    <span className="font-mono text-xs">{preview.artefact_type}</span>
                </Fact>
                <Fact label={t('dq.dataset.artefactTable')} value={preview.artefact_table} />
                <Fact label={t('dq.dataset.targetSubject')} value={preview.target_subject} />
                <Fact label={t('dq.dataset.publish.targetTables')}>
                    {targetsFailed !== '' ? (
                        <span className="text-down">{targetsFailed}</span>
                    ) : targetsLoading ? (
                        <span className="text-ink-muted">{t('common.loading')}</span>
                    ) : targets.length === 0 ? (
                        <span className="text-ink-muted">
                            {t('dq.dataset.publish.targetTablesNone')}
                        </span>
                    ) : (
                        targets.map((one) => (
                            <span key={one} className="block font-mono text-xs">
                                {one}
                            </span>
                        ))
                    )}
                </Fact>
                <Fact label={t('dq.publish.level')}>
                    {t('dq.dataset.publish.levelFrom', {
                        level: preview.level,
                        bundle: bundleLabel,
                    })}
                </Fact>
                <Fact label={t('dq.publish.tenant')}>
                    {tenantLine(t, preview.level, tenantName)}
                </Fact>
                <Fact label={t('dq.dataset.staged')}>{preview.staged_count.toLocaleString()}</Fact>
            </div>
            <p className="text-xs text-ink-faint">{t('dq.dataset.publish.levelHint')}</p>
            <p className="text-xs text-ink-faint">{t('dq.dataset.publish.targetTablesHint')}</p>
        </>
    );
}
