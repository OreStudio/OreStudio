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

import { describe, expect, it } from 'vitest';
import type { z } from 'zod';
import { compareRuns } from './grid-report-comparison.js';
import type { LiveSession } from './sessions.js';

/**
 * The comparison call: what it sends and which refusals it treats as answers.
 *
 * The service decodes strictly, so every field of the request is sent; a pair
 * that read different inputs is an answer carrying the differences, and any
 * other refusal is a failure of the request.
 */

const OK = { outcome: 'ok', code: '', message: '', fields: [] };

interface Call {
    readonly subject: string;
    readonly body: Record<string, unknown>;
}

function sessionAnswering(reply: unknown, calls: Call[]): LiveSession {
    return {
        client: {
            callAuthenticated: async (
                subject: string,
                body: Record<string, unknown>,
                schema: z.ZodType,
            ): Promise<unknown> => {
                calls.push({ subject, body });
                return schema.parse(reply);
            },
        },
    } as unknown as LiveSession;
}

describe('compareRuns', () => {
    it('sends every field of the request, with the runs it names', async () => {
        const calls: Call[] = [];
        await compareRuns(sessionAnswering({ result: OK, rows: [] }, calls), {
            baselineId: 'b',
            candidateId: 'c',
            level: 'measure',
            tolerance: 0,
            onlyMoved: false,
            checkInputs: false,
        });
        expect(calls).toHaveLength(1);
        expect(calls[0]?.subject).toBe('reporting.v1.ops.compare_runs');
        expect(calls[0]?.body).toEqual({
            composite_instance_id: '',
            baseline_id: 'b',
            candidate_id: 'c',
            level: 'measure',
            tolerance: 0,
            only_moved: false,
            check_inputs: false,
        });
    });

    it('answers with the differences when the runs read different inputs', async () => {
        const answer = await compareRuns(
            sessionAnswering(
                {
                    result: { ...OK, outcome: 'failed', code: 'inputs_differ' },
                    differences: [{ input: 'trade', subject: 'T1', baseline: '1', candidate: '2' }],
                },
                [],
            ),
            {
                compositeInstanceId: 'x',
                level: 'trade',
                tolerance: 0,
                onlyMoved: true,
                checkInputs: true,
            },
        );
        expect(answer.differences).toEqual([
            { input: 'trade', subject: 'T1', baseline: '1', candidate: '2' },
        ]);
        expect(answer.rows).toEqual([]);
    });

    it('fails on any other refusal', async () => {
        await expect(
            compareRuns(
                sessionAnswering(
                    { result: { ...OK, outcome: 'failed', code: 'not_a_diff', message: 'no' } },
                    [],
                ),
                {
                    compositeInstanceId: 'x',
                    level: 'trade',
                    tolerance: 0,
                    onlyMoved: true,
                    checkInputs: true,
                },
            ),
        ).rejects.toThrow();
    });
});
