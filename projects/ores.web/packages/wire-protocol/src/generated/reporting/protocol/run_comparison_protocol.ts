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
/**
 * AUTO-GENERATED FILE - DO NOT EDIT MANUALLY
 * Template: ts_protocol.ts.mustache
 * To modify, update the template and regenerate.
 */
import type { Result } from '../../../utility/protocol.js';

export interface RunInputDifference {
    input: string;
    subject: string;
    baseline: string | null;
    candidate: string | null;
}

export interface RunComparisonRow {
    section: string;
    group_key: string;
    store: string;
    family: string;
    measure: string;
    currency: string;
    scenario: string;
    factor: string;
    detail: string;
    baseline_value: number | null;
    candidate_value: number | null;
    baseline_text: string | null;
    candidate_text: string | null;
    change: number | null;
    change_pct: number | null;
    moved: number;
    unchanged: number;
    baseline_only: number;
    candidate_only: number;
}

export interface ClassifiedDifference {
    class_code: string;
    expected_change_id: string | null;
    difference: string;
    family: string;
    measure: string;
    trade_type: string;
    subject_id: string;
    currency: string;
    scenario: string;
    factor: string;
    detail: string;
    baseline_value: number | null;
    candidate_value: number | null;
    change: number | null;
    description: string;
}

export interface CompareRunsRequest {
    composite_instance_id: string;
    baseline_id: string;
    candidate_id: string;
    level: string;
    tolerance: number;
    only_moved: boolean;
    check_inputs: boolean;
    classify: boolean;
}

export interface CompareRunsResponse {
    result: Result;
    baseline_id: string;
    candidate_id: string;
    differences: RunInputDifference[];
    rows: RunComparisonRow[];
    classified: ClassifiedDifference[];
}

export interface RaiseComparisonSignoffRequest {
    composite_instance_id: string;
    reason: string;
    tolerance: number;
}

export interface RaiseComparisonSignoffResponse {
    result: Result;
    request_id: string;
    expected_count: number;
    unexpected_count: number;
    missing_count: number;
}

export const subjects = {
    compare_runs_request: 'reporting.v1.ops.compare_runs',
    raise_comparison_signoff_request: 'reporting.v1.ops.raise_comparison_signoff',
} as const;
/**
 * Whether a message needs an established session first. An operation that
 * produces the session cannot present one, so a client reads this rather than
 * assuming every call carries a token.
 */
export const requiresSession = {
    compare_runs_request: true,
    raise_comparison_signoff_request: true,
} as const;
