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
import type { IrCurveCandidate } from '../domain/ir_curve_candidate.js';
import type { Order } from '../../../utility/protocol.js';
import type { Result } from '../../../utility/protocol.js';

export interface IrCurveCandidateKey {
    id: string;
}

export interface IrCurveCandidateLookup {
    key: IrCurveCandidateKey;
    ir_curve_candidate: IrCurveCandidate | null;
}

export interface IrCurveCandidatesFilter {
    bootstrap_config_id: string | null;
    party_id: string | null;
    id_one_of: string[] | null;
    bootstrap_config_id_one_of: string[] | null;
    party_id_one_of: string[] | null;
}

export interface IrCurveCandidateEvent {
    event_id: string;
    key: IrCurveCandidateKey;
    action: string;
    version: number;
    occurred_at: string;
    correlation_id: string | null;
}

export interface IrCurveCandidateVersionKey {
    ir_curve_candidate: IrCurveCandidateKey;
    version: number;
}

export interface IrCurveCandidateVersionsFilter {
    version: number | null;
    from_version: number | null;
    to_version: number | null;
}

export interface ListIrCurveCandidatesRequest {
    offset: number;
    limit: number;
    order: Order;
    filter: IrCurveCandidatesFilter | null;
    as_of: string | null;
}

export interface ListIrCurveCandidatesResponse {
    result: Result;
    candidates: IrCurveCandidate[];
    total: number;
}

export interface GetIrCurveCandidateRequest {
    key: IrCurveCandidateKey;
}

export interface GetIrCurveCandidateResponse {
    result: Result;
    ir_curve_candidate: IrCurveCandidate | null;
}

export interface GetManyIrCurveCandidatesRequest {
    keys: IrCurveCandidateKey[];
}

export interface GetManyIrCurveCandidatesResponse {
    result: Result;
    entries: IrCurveCandidateLookup[];
}

export interface ListIrCurveCandidateVersionsRequest {
    key: IrCurveCandidateKey;
    offset: number;
    limit: number;
    order: Order;
    filter: IrCurveCandidateVersionsFilter | null;
}

export interface ListIrCurveCandidateVersionsResponse {
    result: Result;
    versions: IrCurveCandidate[];
    total: number;
}

export interface GetIrCurveCandidateVersionRequest {
    key: IrCurveCandidateVersionKey;
}

export interface GetIrCurveCandidateVersionResponse {
    result: Result;
    version: IrCurveCandidate | null;
}

export const subjects = {
    list_ir_curve_candidates_request: 'marketdata.v1.ir_curve_candidates.list',
    get_ir_curve_candidate_request: 'marketdata.v1.ir_curve_candidates.get',
    get_many_ir_curve_candidates_request: 'marketdata.v1.ir_curve_candidates.get_many',
    list_ir_curve_candidate_versions_request: 'marketdata.v1.ir_curve_candidates_versions.list',
    get_ir_curve_candidate_version_request: 'marketdata.v1.ir_curve_candidates_versions.get',
} as const;
/**
 * Whether a message needs an established session first. An operation that
 * produces the session cannot present one, so a client reads this rather than
 * assuming every call carries a token.
 */
export const requiresSession = {
    list_ir_curve_candidates_request: true,
    get_ir_curve_candidate_request: true,
    get_many_ir_curve_candidates_request: true,
    list_ir_curve_candidate_versions_request: true,
    get_ir_curve_candidate_version_request: true,
} as const;

/**
 * The subjects this resource's changes are announced on. One payload is
 * addressed by three subjects, because the last segment is the action the
 * payload reports.
 */
export const eventSubjects = {
    created: 'marketdata.v1.events.ir_curve_candidates.created',
    updated: 'marketdata.v1.events.ir_curve_candidates.updated',
    deleted: 'marketdata.v1.events.ir_curve_candidates.deleted',
} as const;
