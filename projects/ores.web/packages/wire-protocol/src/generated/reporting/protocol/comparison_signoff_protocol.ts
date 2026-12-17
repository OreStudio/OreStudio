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
import type { ComparisonSignoff } from '../domain/comparison_signoff.js';
import type { Order } from '../../../utility/protocol.js';
import type { Result } from '../../../utility/protocol.js';
import type { Scope } from '../../../utility/protocol.js';

export interface ComparisonSignoffKey {
    id: string;
}

export interface ComparisonSignoffLookup {
    key: ComparisonSignoffKey;
    comparison_signoff: ComparisonSignoff | null;
}

export interface ComparisonSignoffsFilter {
    request_id: string | null;
    composite_instance_id: string | null;
    id_one_of: string[] | null;
    request_id_one_of: string[] | null;
    composite_instance_id_one_of: string[] | null;
}

export interface ComparisonSignoffEvent {
    event_id: string;
    key: ComparisonSignoffKey;
    action: string;
    version: number;
    occurred_at: string;
    correlation_id: string | null;
}

export interface ComparisonSignoffVersionKey {
    comparison_signoff: ComparisonSignoffKey;
    version: number;
}

export interface ComparisonSignoffVersionsFilter {
    version: number | null;
    from_version: number | null;
    to_version: number | null;
}

export interface ListComparisonSignoffsRequest {
    offset: number;
    limit: number;
    order: Order;
    filter: ComparisonSignoffsFilter | null;
    as_of: string | null;
}

export interface ListComparisonSignoffsResponse {
    result: Result;
    signoffs: ComparisonSignoff[];
    total: number;
}

export interface GetComparisonSignoffRequest {
    key: ComparisonSignoffKey;
}

export interface GetComparisonSignoffResponse {
    result: Result;
    comparison_signoff: ComparisonSignoff | null;
}

export interface GetManyComparisonSignoffsRequest {
    keys: ComparisonSignoffKey[];
}

export interface GetManyComparisonSignoffsResponse {
    result: Result;
    entries: ComparisonSignoffLookup[];
}

export interface ListByRequestIdComparisonSignoffsRequest {
    request_id: string;
    scope: Scope;
    offset: number;
    limit: number;
    order: Order;
    filter: ComparisonSignoffsFilter | null;
}

export interface ListByRequestIdComparisonSignoffsResponse {
    result: Result;
    signoffs: ComparisonSignoff[];
    total: number;
}

export interface ListComparisonSignoffVersionsRequest {
    key: ComparisonSignoffKey;
    offset: number;
    limit: number;
    order: Order;
    filter: ComparisonSignoffVersionsFilter | null;
}

export interface ListComparisonSignoffVersionsResponse {
    result: Result;
    versions: ComparisonSignoff[];
    total: number;
}

export interface GetComparisonSignoffVersionRequest {
    key: ComparisonSignoffVersionKey;
}

export interface GetComparisonSignoffVersionResponse {
    result: Result;
    version: ComparisonSignoff | null;
}

export const subjects = {
    list_comparison_signoffs_request: 'reporting.v1.comparison_signoffs.list',
    get_comparison_signoff_request: 'reporting.v1.comparison_signoffs.get',
    get_many_comparison_signoffs_request: 'reporting.v1.comparison_signoffs.get_many',
    list_by_request_id_comparison_signoffs_request:
        'reporting.v1.comparison_signoffs.list_by_request_id',
    list_comparison_signoff_versions_request: 'reporting.v1.comparison_signoffs_versions.list',
    get_comparison_signoff_version_request: 'reporting.v1.comparison_signoffs_versions.get',
} as const;
/**
 * Whether a message needs an established session first. An operation that
 * produces the session cannot present one, so a client reads this rather than
 * assuming every call carries a token.
 */
export const requiresSession = {
    list_comparison_signoffs_request: true,
    get_comparison_signoff_request: true,
    get_many_comparison_signoffs_request: true,
    list_by_request_id_comparison_signoffs_request: true,
    list_comparison_signoff_versions_request: true,
    get_comparison_signoff_version_request: true,
} as const;

/**
 * The subjects this resource's changes are announced on. One payload is
 * addressed by three subjects, because the last segment is the action the
 * payload reports.
 */
export const eventSubjects = {
    created: 'reporting.v1.events.comparison_signoffs.created',
    updated: 'reporting.v1.events.comparison_signoffs.updated',
    deleted: 'reporting.v1.events.comparison_signoffs.deleted',
} as const;
