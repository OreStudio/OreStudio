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

import { z } from 'zod';
import { subjects as comparisonSubjects } from '@ores/wire-protocol/generated/reporting/protocol/run_comparison_protocol';
import { refusal, resultSchema } from './refdata-calls.js';
import type { LiveSession } from './sessions.js';

/*
 * The comparison of two report runs, as the reporting service answers it from
 * the database. The join is the service's; the BFF names the pair and the
 * reading.
 */

const figure = z.number().nullable().default(null);
const optionalText = z.string().nullable().default(null);

export const comparisonRowSchema = z.object({
    section: z.string(),
    group_key: z.string().default(''),
    store: z.string().default(''),
    family: z.string().default(''),
    measure: z.string().default(''),
    currency: z.string().default(''),
    scenario: z.string().default(''),
    factor: z.string().default(''),
    detail: z.string().default(''),
    baseline_value: figure,
    candidate_value: figure,
    baseline_text: optionalText,
    candidate_text: optionalText,
    change: figure,
    change_pct: figure,
    moved: z.number().default(0),
    unchanged: z.number().default(0),
    baseline_only: z.number().default(0),
    candidate_only: z.number().default(0),
});

export const inputDifferenceSchema = z.object({
    input: z.string(),
    subject: z.string().default(''),
    baseline: optionalText,
    candidate: optionalText,
});

export const comparisonSchema = z.object({
    result: resultSchema,
    baseline_id: z.string().default(''),
    candidate_id: z.string().default(''),
    differences: z.array(inputDifferenceSchema).default([]),
    rows: z.array(comparisonRowSchema).default([]),
});

export type ComparisonRow = z.infer<typeof comparisonRowSchema>;
export type Comparison = z.infer<typeof comparisonSchema>;

/** What a comparison is asked for: a diff composite, or two runs, and the reading. */
export interface CompareRequest {
    readonly compositeInstanceId?: string;
    readonly baselineId?: string;
    readonly candidateId?: string;
    readonly level: 'trade' | 'book' | 'counterparty' | 'measure';
    readonly tolerance: number;
    readonly onlyMoved: boolean;
    readonly checkInputs: boolean;
}

/**
 * The comparison the reporting service answers. A pair that read different
 * inputs is an answer, with the differences, when the inputs were checked; any
 * other refusal is a failure of the request.
 */
export async function compareRuns(
    session: LiveSession,
    request: CompareRequest,
): Promise<Comparison> {
    const reply = await session.client.callAuthenticated(
        comparisonSubjects.compare_runs_request,
        {
            composite_instance_id: request.compositeInstanceId ?? '',
            baseline_id: request.baselineId ?? '',
            candidate_id: request.candidateId ?? '',
            level: request.level,
            tolerance: request.tolerance,
            only_moved: request.onlyMoved,
            check_inputs: request.checkInputs,
        },
        comparisonSchema,
    );
    if (reply.result.outcome !== 'ok' && reply.result.code !== 'inputs_differ') {
        throw refusal(reply.result);
    }
    return reply;
}
