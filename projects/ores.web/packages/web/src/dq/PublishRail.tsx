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
import type { WorkflowProgress } from '@ores/wire-protocol/browser';
import { RunStep } from '../journeys/parts.js';
import type { PublishMode } from '../api/dq.js';
import { useTranslation } from '../i18n/Provider.js';
import { Fact, Notice } from '../ui/Primitives.js';

/**
 * The rail a publish walks, and the run it starts.
 *
 * A person who has published a bundle has to recognise the publish of one
 * dataset, so both screens draw the steps and the run from here and neither
 * owns a copy that can drift: the steps are the same words and marks, and the
 * run states each dataset's step from the workflow engine's own answer.
 */

/** The statuses of a run that has not settled. */
export const OPEN_RUN = new Set(['', 'pending', 'in_progress', 'compensating']);

/** The steps of a publish rail, with the one in view marked and the ones before it done. */
export function Rail({
    steps,
    step,
    labelOf,
}: {
    readonly steps: readonly string[];
    readonly step: string;
    /** What one step is called, which each screen words for its own rail. */
    readonly labelOf: (step: string) => string;
}): ReactNode {
    const current = steps.indexOf(step);
    return (
        <ol className="flex flex-wrap gap-x-4 gap-y-1 text-xs">
            {steps.map((one, index) => (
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
                    {labelOf(one)}
                </li>
            ))}
        </ol>
    );
}

/** The run as the workflow engine holds it, one step per dataset. */
export function Run({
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
