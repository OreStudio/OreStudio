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
import type { Licence } from '../domain/licence.js';
import type { ChangeIntent } from '../../../utility/protocol.js';
import type { Order } from '../../../utility/protocol.js';
import type { Precondition } from '../../../utility/protocol.js';
import type { Result } from '../../../utility/protocol.js';

export interface LicenceKey {
    code: string;
}

export interface LicenceWrite {
    code: string;
    name: string;
    description: string;
    terms_url: string;
    credit: string;
    acceptance_authority: string;
    acceptance_code: string;
}

export interface LicenceChange {
    write: LicenceWrite;
    precondition: Precondition;
}

export interface LicenceRemoval {
    key: LicenceKey;
    precondition: Precondition;
}

export interface LicenceLookup {
    key: LicenceKey;
    licence: Licence | null;
}

export interface LicencesFilter {
    code_one_of: string[] | null;
}

export interface LicenceEvent {
    event_id: string;
    key: LicenceKey;
    action: string;
    version: number;
    occurred_at: string;
    correlation_id: string | null;
}

export interface LicenceVersionKey {
    licence: LicenceKey;
    version: number;
}

export interface LicenceVersionsFilter {
    version: number | null;
    from_version: number | null;
    to_version: number | null;
}

export interface ListLicencesRequest {
    offset: number;
    limit: number;
    order: Order;
    filter: LicencesFilter | null;
    as_of: string | null;
}

export interface ListLicencesResponse {
    result: Result;
    licences: Licence[];
    total: number;
}

export interface GetLicenceRequest {
    key: LicenceKey;
}

export interface GetLicenceResponse {
    result: Result;
    licence: Licence | null;
}

export interface GetManyLicencesRequest {
    keys: LicenceKey[];
}

export interface GetManyLicencesResponse {
    result: Result;
    entries: LicenceLookup[];
}

export interface PutLicenceRequest {
    change: LicenceChange;
    intent: ChangeIntent;
}

export interface PutLicenceResponse {
    result: Result;
    licence: Licence | null;
}

export interface PutManyLicencesRequest {
    changes: LicenceChange[];
    intent: ChangeIntent;
}

export interface PutManyLicencesResponse {
    result: Result;
    licences: Licence[];
}

export interface DeleteLicenceRequest {
    removal: LicenceRemoval;
    intent: ChangeIntent;
}

export interface DeleteLicenceResponse {
    result: Result;
}

export interface DeleteManyLicencesRequest {
    removals: LicenceRemoval[];
    intent: ChangeIntent;
}

export interface DeleteManyLicencesResponse {
    result: Result;
}

export interface ListLicenceVersionsRequest {
    key: LicenceKey;
    offset: number;
    limit: number;
    order: Order;
    filter: LicenceVersionsFilter | null;
}

export interface ListLicenceVersionsResponse {
    result: Result;
    versions: Licence[];
    total: number;
}

export interface GetLicenceVersionRequest {
    key: LicenceVersionKey;
}

export interface GetLicenceVersionResponse {
    result: Result;
    version: Licence | null;
}

export const subjects = {
    list_licences_request: 'dq.v1.licences.list',
    get_licence_request: 'dq.v1.licences.get',
    get_many_licences_request: 'dq.v1.licences.get_many',
    put_licence_request: 'dq.v1.licences.put',
    put_many_licences_request: 'dq.v1.licences.put_many',
    delete_licence_request: 'dq.v1.licences.delete',
    delete_many_licences_request: 'dq.v1.licences.delete_many',
    list_licence_versions_request: 'dq.v1.licences_versions.list',
    get_licence_version_request: 'dq.v1.licences_versions.get',
} as const;
/**
 * Whether a message needs an established session first. An operation that
 * produces the session cannot present one, so a client reads this rather than
 * assuming every call carries a token.
 */
export const requiresSession = {
    list_licences_request: true,
    get_licence_request: true,
    get_many_licences_request: true,
    put_licence_request: true,
    put_many_licences_request: true,
    delete_licence_request: true,
    delete_many_licences_request: true,
    list_licence_versions_request: true,
    get_licence_version_request: true,
} as const;

/**
 * The subjects this resource's changes are announced on. One payload is
 * addressed by three subjects, because the last segment is the action the
 * payload reports.
 */
export const eventSubjects = {
    created: 'dq.v1.events.licences.created',
    updated: 'dq.v1.events.licences.updated',
    deleted: 'dq.v1.events.licences.deleted',
} as const;
