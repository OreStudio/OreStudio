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
import type { AppVersionExpectedChange } from '../domain/app_version_expected_change.js';
import type { ChangeIntent } from '../../../utility/protocol.js';
import type { Order } from '../../../utility/protocol.js';
import type { Precondition } from '../../../utility/protocol.js';
import type { Result } from '../../../utility/protocol.js';
import type { Scope } from '../../../utility/protocol.js';

export interface AppVersionExpectedChangeKey {
    id: string;
}

export interface AppVersionExpectedChangeWrite {
    id: string;
    app_version_id: string;
    family: string | null;
    measure: string | null;
    trade_type: string | null;
    change_kind: string;
    tolerance: number | null;
    description: string;
}

export interface AppVersionExpectedChangeChange {
    write: AppVersionExpectedChangeWrite;
    precondition: Precondition;
}

export interface AppVersionExpectedChangeRemoval {
    key: AppVersionExpectedChangeKey;
    precondition: Precondition;
}

export interface AppVersionExpectedChangeLookup {
    key: AppVersionExpectedChangeKey;
    app_version_expected_change: AppVersionExpectedChange | null;
}

export interface AppVersionExpectedChangesFilter {
    app_version_id: string | null;
    id_one_of: string[] | null;
    app_version_id_one_of: string[] | null;
}

export interface AppVersionExpectedChangeEvent {
    event_id: string;
    key: AppVersionExpectedChangeKey;
    action: string;
    version: number;
    occurred_at: string;
    correlation_id: string | null;
}

export interface AppVersionExpectedChangeVersionKey {
    app_version_expected_change: AppVersionExpectedChangeKey;
    version: number;
}

export interface AppVersionExpectedChangeVersionsFilter {
    version: number | null;
    from_version: number | null;
    to_version: number | null;
}

export interface ListAppVersionExpectedChangesRequest {
    offset: number;
    limit: number;
    order: Order;
    filter: AppVersionExpectedChangesFilter | null;
    as_of: string | null;
}

export interface ListAppVersionExpectedChangesResponse {
    result: Result;
    expected_changes: AppVersionExpectedChange[];
    total: number;
}

export interface GetAppVersionExpectedChangeRequest {
    key: AppVersionExpectedChangeKey;
}

export interface GetAppVersionExpectedChangeResponse {
    result: Result;
    app_version_expected_change: AppVersionExpectedChange | null;
}

export interface GetManyAppVersionExpectedChangesRequest {
    keys: AppVersionExpectedChangeKey[];
}

export interface GetManyAppVersionExpectedChangesResponse {
    result: Result;
    entries: AppVersionExpectedChangeLookup[];
}

export interface PutAppVersionExpectedChangeRequest {
    change: AppVersionExpectedChangeChange;
    intent: ChangeIntent;
}

export interface PutAppVersionExpectedChangeResponse {
    result: Result;
    app_version_expected_change: AppVersionExpectedChange | null;
}

export interface PutManyAppVersionExpectedChangesRequest {
    changes: AppVersionExpectedChangeChange[];
    intent: ChangeIntent;
}

export interface PutManyAppVersionExpectedChangesResponse {
    result: Result;
    expected_changes: AppVersionExpectedChange[];
}

export interface DeleteAppVersionExpectedChangeRequest {
    removal: AppVersionExpectedChangeRemoval;
    intent: ChangeIntent;
}

export interface DeleteAppVersionExpectedChangeResponse {
    result: Result;
}

export interface DeleteManyAppVersionExpectedChangesRequest {
    removals: AppVersionExpectedChangeRemoval[];
    intent: ChangeIntent;
}

export interface DeleteManyAppVersionExpectedChangesResponse {
    result: Result;
}

export interface ListByAppVersionIdAppVersionExpectedChangesRequest {
    app_version_id: string;
    scope: Scope;
    offset: number;
    limit: number;
    order: Order;
    filter: AppVersionExpectedChangesFilter | null;
}

export interface ListByAppVersionIdAppVersionExpectedChangesResponse {
    result: Result;
    expected_changes: AppVersionExpectedChange[];
    total: number;
}

export interface ListAppVersionExpectedChangeVersionsRequest {
    key: AppVersionExpectedChangeKey;
    offset: number;
    limit: number;
    order: Order;
    filter: AppVersionExpectedChangeVersionsFilter | null;
}

export interface ListAppVersionExpectedChangeVersionsResponse {
    result: Result;
    versions: AppVersionExpectedChange[];
    total: number;
}

export interface GetAppVersionExpectedChangeVersionRequest {
    key: AppVersionExpectedChangeVersionKey;
}

export interface GetAppVersionExpectedChangeVersionResponse {
    result: Result;
    version: AppVersionExpectedChange | null;
}

export const subjects = {
    list_app_version_expected_changes_request: 'compute.v1.app_version_expected_changes.list',
    get_app_version_expected_change_request: 'compute.v1.app_version_expected_changes.get',
    get_many_app_version_expected_changes_request:
        'compute.v1.app_version_expected_changes.get_many',
    put_app_version_expected_change_request: 'compute.v1.app_version_expected_changes.put',
    put_many_app_version_expected_changes_request:
        'compute.v1.app_version_expected_changes.put_many',
    delete_app_version_expected_change_request: 'compute.v1.app_version_expected_changes.delete',
    delete_many_app_version_expected_changes_request:
        'compute.v1.app_version_expected_changes.delete_many',
    list_by_app_version_id_app_version_expected_changes_request:
        'compute.v1.app_version_expected_changes.list_by_app_version_id',
    list_app_version_expected_change_versions_request:
        'compute.v1.app_version_expected_changes_versions.list',
    get_app_version_expected_change_version_request:
        'compute.v1.app_version_expected_changes_versions.get',
} as const;
/**
 * Whether a message needs an established session first. An operation that
 * produces the session cannot present one, so a client reads this rather than
 * assuming every call carries a token.
 */
export const requiresSession = {
    list_app_version_expected_changes_request: true,
    get_app_version_expected_change_request: true,
    get_many_app_version_expected_changes_request: true,
    put_app_version_expected_change_request: true,
    put_many_app_version_expected_changes_request: true,
    delete_app_version_expected_change_request: true,
    delete_many_app_version_expected_changes_request: true,
    list_by_app_version_id_app_version_expected_changes_request: true,
    list_app_version_expected_change_versions_request: true,
    get_app_version_expected_change_version_request: true,
} as const;

/**
 * The subjects this resource's changes are announced on. One payload is
 * addressed by three subjects, because the last segment is the action the
 * payload reports.
 */
export const eventSubjects = {
    created: 'compute.v1.events.app_version_expected_changes.created',
    updated: 'compute.v1.events.app_version_expected_changes.updated',
    deleted: 'compute.v1.events.app_version_expected_changes.deleted',
} as const;
