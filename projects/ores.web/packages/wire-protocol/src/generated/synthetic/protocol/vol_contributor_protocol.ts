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
import type { VolContributor } from '../domain/vol_contributor.js';
import type { ChangeIntent } from '../../../utility/protocol.js';
import type { Order } from '../../../utility/protocol.js';
import type { Precondition } from '../../../utility/protocol.js';
import type { Result } from '../../../utility/protocol.js';

export interface VolContributorKey {
    id: string;
}

export interface VolContributorWrite {
    id: string;
    provider_code: string;
    surface_kind: string;
    noise: number;
    wing_widening: number;
    expiry_widening: number;
    quote_step: number;
    missing_probability: number;
    stale_probability: number;
    outlier_probability: number;
    outlier_size: number;
    bias: number;
}

export interface VolContributorChange {
    write: VolContributorWrite;
    precondition: Precondition;
}

export interface VolContributorRemoval {
    key: VolContributorKey;
    precondition: Precondition;
}

export interface VolContributorLookup {
    key: VolContributorKey;
    vol_contributor: VolContributor | null;
}

export interface VolContributorsFilter {
    id_one_of: string[] | null;
}

export interface VolContributorEvent {
    event_id: string;
    key: VolContributorKey;
    action: string;
    version: number;
    occurred_at: string;
    correlation_id: string | null;
}

export interface VolContributorVersionKey {
    vol_contributor: VolContributorKey;
    version: number;
}

export interface VolContributorVersionsFilter {
    version: number | null;
    from_version: number | null;
    to_version: number | null;
}

export interface ListVolContributorsRequest {
    offset: number;
    limit: number;
    order: Order;
    filter: VolContributorsFilter | null;
    as_of: string | null;
}

export interface ListVolContributorsResponse {
    result: Result;
    vol_contributors: VolContributor[];
    total: number;
}

export interface GetVolContributorRequest {
    key: VolContributorKey;
}

export interface GetVolContributorResponse {
    result: Result;
    vol_contributor: VolContributor | null;
}

export interface GetManyVolContributorsRequest {
    keys: VolContributorKey[];
}

export interface GetManyVolContributorsResponse {
    result: Result;
    entries: VolContributorLookup[];
}

export interface PutVolContributorRequest {
    change: VolContributorChange;
    intent: ChangeIntent;
}

export interface PutVolContributorResponse {
    result: Result;
    vol_contributor: VolContributor | null;
}

export interface PutManyVolContributorsRequest {
    changes: VolContributorChange[];
    intent: ChangeIntent;
}

export interface PutManyVolContributorsResponse {
    result: Result;
    vol_contributors: VolContributor[];
}

export interface DeleteVolContributorRequest {
    removal: VolContributorRemoval;
    intent: ChangeIntent;
}

export interface DeleteVolContributorResponse {
    result: Result;
}

export interface DeleteManyVolContributorsRequest {
    removals: VolContributorRemoval[];
    intent: ChangeIntent;
}

export interface DeleteManyVolContributorsResponse {
    result: Result;
}

export interface ListVolContributorVersionsRequest {
    key: VolContributorKey;
    offset: number;
    limit: number;
    order: Order;
    filter: VolContributorVersionsFilter | null;
}

export interface ListVolContributorVersionsResponse {
    result: Result;
    versions: VolContributor[];
    total: number;
}

export interface GetVolContributorVersionRequest {
    key: VolContributorVersionKey;
}

export interface GetVolContributorVersionResponse {
    result: Result;
    version: VolContributor | null;
}

export const subjects = {
    list_vol_contributors_request: 'synthetic.v1.vol_contributors.list',
    get_vol_contributor_request: 'synthetic.v1.vol_contributors.get',
    get_many_vol_contributors_request: 'synthetic.v1.vol_contributors.get_many',
    put_vol_contributor_request: 'synthetic.v1.vol_contributors.put',
    put_many_vol_contributors_request: 'synthetic.v1.vol_contributors.put_many',
    delete_vol_contributor_request: 'synthetic.v1.vol_contributors.delete',
    delete_many_vol_contributors_request: 'synthetic.v1.vol_contributors.delete_many',
    list_vol_contributor_versions_request: 'synthetic.v1.vol_contributors_versions.list',
    get_vol_contributor_version_request: 'synthetic.v1.vol_contributors_versions.get',
} as const;
/**
 * Whether a message needs an established session first. An operation that
 * produces the session cannot present one, so a client reads this rather than
 * assuming every call carries a token.
 */
export const requiresSession = {
    list_vol_contributors_request: true,
    get_vol_contributor_request: true,
    get_many_vol_contributors_request: true,
    put_vol_contributor_request: true,
    put_many_vol_contributors_request: true,
    delete_vol_contributor_request: true,
    delete_many_vol_contributors_request: true,
    list_vol_contributor_versions_request: true,
    get_vol_contributor_version_request: true,
} as const;

/**
 * The subjects this resource's changes are announced on. One payload is
 * addressed by three subjects, because the last segment is the action the
 * payload reports.
 */
export const eventSubjects = {
    created: 'synthetic.v1.events.vol_contributors.created',
    updated: 'synthetic.v1.events.vol_contributors.updated',
    deleted: 'synthetic.v1.events.vol_contributors.deleted',
} as const;
