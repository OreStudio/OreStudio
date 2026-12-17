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
import type { AppDefault } from '../domain/app_default.js';
import type { ChangeIntent } from '../../../utility/protocol.js';
import type { Order } from '../../../utility/protocol.js';
import type { Precondition } from '../../../utility/protocol.js';
import type { Result } from '../../../utility/protocol.js';
import type { Scope } from '../../../utility/protocol.js';

export interface AppDefaultKey {
    app_id: string;
}

export interface AppDefaultWrite {
    id: string;
    app_id: string;
    app_version_id: string;
}

export interface AppDefaultChange {
    write: AppDefaultWrite;
    precondition: Precondition;
}

export interface AppDefaultRemoval {
    key: AppDefaultKey;
    precondition: Precondition;
}

export interface AppDefaultLookup {
    key: AppDefaultKey;
    app_default: AppDefault | null;
}

export interface AppDefaultsFilter {
    app_id: string | null;
    id_one_of: string[] | null;
    app_id_one_of: string[] | null;
}

export interface AppDefaultEvent {
    event_id: string;
    key: AppDefaultKey;
    action: string;
    version: number;
    occurred_at: string;
    correlation_id: string | null;
}

export interface AppDefaultVersionKey {
    app_default: AppDefaultKey;
    version: number;
}

export interface AppDefaultVersionsFilter {
    version: number | null;
    from_version: number | null;
    to_version: number | null;
}

export interface ListAppDefaultsRequest {
    offset: number;
    limit: number;
    order: Order;
    filter: AppDefaultsFilter | null;
    as_of: string | null;
}

export interface ListAppDefaultsResponse {
    result: Result;
    app_defaults: AppDefault[];
    total: number;
}

export interface GetAppDefaultRequest {
    key: AppDefaultKey;
}

export interface GetAppDefaultResponse {
    result: Result;
    app_default: AppDefault | null;
}

export interface GetManyAppDefaultsRequest {
    keys: AppDefaultKey[];
}

export interface GetManyAppDefaultsResponse {
    result: Result;
    entries: AppDefaultLookup[];
}

export interface PutAppDefaultRequest {
    change: AppDefaultChange;
    intent: ChangeIntent;
}

export interface PutAppDefaultResponse {
    result: Result;
    app_default: AppDefault | null;
}

export interface PutManyAppDefaultsRequest {
    changes: AppDefaultChange[];
    intent: ChangeIntent;
}

export interface PutManyAppDefaultsResponse {
    result: Result;
    app_defaults: AppDefault[];
}

export interface DeleteAppDefaultRequest {
    removal: AppDefaultRemoval;
    intent: ChangeIntent;
}

export interface DeleteAppDefaultResponse {
    result: Result;
}

export interface DeleteManyAppDefaultsRequest {
    removals: AppDefaultRemoval[];
    intent: ChangeIntent;
}

export interface DeleteManyAppDefaultsResponse {
    result: Result;
}

export interface ListByAppIdAppDefaultsRequest {
    app_id: string;
    scope: Scope;
    offset: number;
    limit: number;
    order: Order;
    filter: AppDefaultsFilter | null;
}

export interface ListByAppIdAppDefaultsResponse {
    result: Result;
    app_defaults: AppDefault[];
    total: number;
}

export interface ListAppDefaultVersionsRequest {
    key: AppDefaultKey;
    offset: number;
    limit: number;
    order: Order;
    filter: AppDefaultVersionsFilter | null;
}

export interface ListAppDefaultVersionsResponse {
    result: Result;
    versions: AppDefault[];
    total: number;
}

export interface GetAppDefaultVersionRequest {
    key: AppDefaultVersionKey;
}

export interface GetAppDefaultVersionResponse {
    result: Result;
    version: AppDefault | null;
}

export const subjects = {
    list_app_defaults_request: 'compute.v1.app_defaults.list',
    get_app_default_request: 'compute.v1.app_defaults.get',
    get_many_app_defaults_request: 'compute.v1.app_defaults.get_many',
    put_app_default_request: 'compute.v1.app_defaults.put',
    put_many_app_defaults_request: 'compute.v1.app_defaults.put_many',
    delete_app_default_request: 'compute.v1.app_defaults.delete',
    delete_many_app_defaults_request: 'compute.v1.app_defaults.delete_many',
    list_by_app_id_app_defaults_request: 'compute.v1.app_defaults.list_by_app_id',
    list_app_default_versions_request: 'compute.v1.app_defaults_versions.list',
    get_app_default_version_request: 'compute.v1.app_defaults_versions.get',
} as const;
/**
 * Whether a message needs an established session first. An operation that
 * produces the session cannot present one, so a client reads this rather than
 * assuming every call carries a token.
 */
export const requiresSession = {
    list_app_defaults_request: true,
    get_app_default_request: true,
    get_many_app_defaults_request: true,
    put_app_default_request: true,
    put_many_app_defaults_request: true,
    delete_app_default_request: true,
    delete_many_app_defaults_request: true,
    list_by_app_id_app_defaults_request: true,
    list_app_default_versions_request: true,
    get_app_default_version_request: true,
} as const;

/**
 * The subjects this resource's changes are announced on. One payload is
 * addressed by three subjects, because the last segment is the action the
 * payload reports.
 */
export const eventSubjects = {
    created: 'compute.v1.events.app_defaults.created',
    updated: 'compute.v1.events.app_defaults.updated',
    deleted: 'compute.v1.events.app_defaults.deleted',
} as const;
