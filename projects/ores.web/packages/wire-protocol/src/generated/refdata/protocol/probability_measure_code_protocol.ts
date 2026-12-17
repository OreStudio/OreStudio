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
import type { ProbabilityMeasureCode } from '../domain/probability_measure_code.js';
import type { ChangeIntent } from '../../../utility/protocol.js';
import type { Order } from '../../../utility/protocol.js';
import type { Precondition } from '../../../utility/protocol.js';
import type { Result } from '../../../utility/protocol.js';

export interface ProbabilityMeasureCodeKey {
    code: string;
}

export interface ProbabilityMeasureCodeWrite {
    code: string;
    name: string;
    description: string;
    display_order: number;
}

export interface ProbabilityMeasureCodeChange {
    write: ProbabilityMeasureCodeWrite;
    precondition: Precondition;
}

export interface ProbabilityMeasureCodeRemoval {
    key: ProbabilityMeasureCodeKey;
    precondition: Precondition;
}

export interface ProbabilityMeasureCodeLookup {
    key: ProbabilityMeasureCodeKey;
    probability_measure_code: ProbabilityMeasureCode | null;
}

export interface ProbabilityMeasureCodesFilter {
    code_one_of: string[] | null;
}

export interface ProbabilityMeasureCodeEvent {
    event_id: string;
    key: ProbabilityMeasureCodeKey;
    action: string;
    version: number;
    occurred_at: string;
    correlation_id: string | null;
}

export interface ProbabilityMeasureCodeVersionKey {
    probability_measure_code: ProbabilityMeasureCodeKey;
    version: number;
}

export interface ProbabilityMeasureCodeVersionsFilter {
    version: number | null;
    from_version: number | null;
    to_version: number | null;
}

export interface ListProbabilityMeasureCodesRequest {
    offset: number;
    limit: number;
    order: Order;
    filter: ProbabilityMeasureCodesFilter | null;
    as_of: string | null;
}

export interface ListProbabilityMeasureCodesResponse {
    result: Result;
    probability_measures: ProbabilityMeasureCode[];
    total: number;
}

export interface GetProbabilityMeasureCodeRequest {
    key: ProbabilityMeasureCodeKey;
}

export interface GetProbabilityMeasureCodeResponse {
    result: Result;
    probability_measure_code: ProbabilityMeasureCode | null;
}

export interface GetManyProbabilityMeasureCodesRequest {
    keys: ProbabilityMeasureCodeKey[];
}

export interface GetManyProbabilityMeasureCodesResponse {
    result: Result;
    entries: ProbabilityMeasureCodeLookup[];
}

export interface PutProbabilityMeasureCodeRequest {
    change: ProbabilityMeasureCodeChange;
    intent: ChangeIntent;
}

export interface PutProbabilityMeasureCodeResponse {
    result: Result;
    probability_measure_code: ProbabilityMeasureCode | null;
}

export interface PutManyProbabilityMeasureCodesRequest {
    changes: ProbabilityMeasureCodeChange[];
    intent: ChangeIntent;
}

export interface PutManyProbabilityMeasureCodesResponse {
    result: Result;
    probability_measures: ProbabilityMeasureCode[];
}

export interface DeleteProbabilityMeasureCodeRequest {
    removal: ProbabilityMeasureCodeRemoval;
    intent: ChangeIntent;
}

export interface DeleteProbabilityMeasureCodeResponse {
    result: Result;
}

export interface DeleteManyProbabilityMeasureCodesRequest {
    removals: ProbabilityMeasureCodeRemoval[];
    intent: ChangeIntent;
}

export interface DeleteManyProbabilityMeasureCodesResponse {
    result: Result;
}

export interface ListProbabilityMeasureCodeVersionsRequest {
    key: ProbabilityMeasureCodeKey;
    offset: number;
    limit: number;
    order: Order;
    filter: ProbabilityMeasureCodeVersionsFilter | null;
}

export interface ListProbabilityMeasureCodeVersionsResponse {
    result: Result;
    versions: ProbabilityMeasureCode[];
    total: number;
}

export interface GetProbabilityMeasureCodeVersionRequest {
    key: ProbabilityMeasureCodeVersionKey;
}

export interface GetProbabilityMeasureCodeVersionResponse {
    result: Result;
    version: ProbabilityMeasureCode | null;
}

export const subjects = {
    list_probability_measure_codes_request: 'refdata.v1.probability_measure_codes.list',
    get_probability_measure_code_request: 'refdata.v1.probability_measure_codes.get',
    get_many_probability_measure_codes_request: 'refdata.v1.probability_measure_codes.get_many',
    put_probability_measure_code_request: 'refdata.v1.probability_measure_codes.put',
    put_many_probability_measure_codes_request: 'refdata.v1.probability_measure_codes.put_many',
    delete_probability_measure_code_request: 'refdata.v1.probability_measure_codes.delete',
    delete_many_probability_measure_codes_request:
        'refdata.v1.probability_measure_codes.delete_many',
    list_probability_measure_code_versions_request:
        'refdata.v1.probability_measure_codes_versions.list',
    get_probability_measure_code_version_request:
        'refdata.v1.probability_measure_codes_versions.get',
} as const;
/**
 * Whether a message needs an established session first. An operation that
 * produces the session cannot present one, so a client reads this rather than
 * assuming every call carries a token.
 */
export const requiresSession = {
    list_probability_measure_codes_request: true,
    get_probability_measure_code_request: true,
    get_many_probability_measure_codes_request: true,
    put_probability_measure_code_request: true,
    put_many_probability_measure_codes_request: true,
    delete_probability_measure_code_request: true,
    delete_many_probability_measure_codes_request: true,
    list_probability_measure_code_versions_request: true,
    get_probability_measure_code_version_request: true,
} as const;

/**
 * The subjects this resource's changes are announced on. One payload is
 * addressed by three subjects, because the last segment is the action the
 * payload reports.
 */
export const eventSubjects = {
    created: 'refdata.v1.events.probability_measure_codes.created',
    updated: 'refdata.v1.events.probability_measure_codes.updated',
    deleted: 'refdata.v1.events.probability_measure_codes.deleted',
} as const;
