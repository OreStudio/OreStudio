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
import type { DatasetLicence } from '../domain/dataset_licence.js';
import type { ChangeIntent } from '../../../utility/protocol.js';
import type { Order } from '../../../utility/protocol.js';
import type { Precondition } from '../../../utility/protocol.js';
import type { Result } from '../../../utility/protocol.js';
import type { Scope } from '../../../utility/protocol.js';

export interface DatasetLicenceKey {
    licence_code: string;
    dataset_code: string;
}

export interface DatasetLicenceWrite {
    licence_code: string;
    dataset_code: string;
    display_order: number;
}

export interface DatasetLicenceChange {
    write: DatasetLicenceWrite;
    precondition: Precondition;
}

export interface DatasetLicenceRemoval {
    key: DatasetLicenceKey;
    precondition: Precondition;
}

export interface DatasetLicenceLookup {
    key: DatasetLicenceKey;
    dataset_licence: DatasetLicence | null;
}

export interface DatasetLicencesFilter {
    licence_code: string | null;
    licence_code_one_of: string[] | null;
}

export interface DatasetLicenceEvent {
    event_id: string;
    key: DatasetLicenceKey;
    action: string;
    version: number;
    occurred_at: string;
    correlation_id: string | null;
}

export interface ListDatasetLicencesRequest {
    offset: number;
    limit: number;
    order: Order;
    filter: DatasetLicencesFilter | null;
}

export interface ListDatasetLicencesResponse {
    result: Result;
    dataset_licences: DatasetLicence[];
    total: number;
}

export interface GetDatasetLicenceRequest {
    key: DatasetLicenceKey;
}

export interface GetDatasetLicenceResponse {
    result: Result;
    dataset_licence: DatasetLicence | null;
}

export interface GetManyDatasetLicencesRequest {
    keys: DatasetLicenceKey[];
}

export interface GetManyDatasetLicencesResponse {
    result: Result;
    entries: DatasetLicenceLookup[];
}

export interface PutDatasetLicenceRequest {
    change: DatasetLicenceChange;
    intent: ChangeIntent;
}

export interface PutDatasetLicenceResponse {
    result: Result;
    dataset_licence: DatasetLicence | null;
}

export interface PutManyDatasetLicencesRequest {
    changes: DatasetLicenceChange[];
    intent: ChangeIntent;
}

export interface PutManyDatasetLicencesResponse {
    result: Result;
    dataset_licences: DatasetLicence[];
}

export interface DeleteDatasetLicenceRequest {
    removal: DatasetLicenceRemoval;
    intent: ChangeIntent;
}

export interface DeleteDatasetLicenceResponse {
    result: Result;
}

export interface DeleteManyDatasetLicencesRequest {
    removals: DatasetLicenceRemoval[];
    intent: ChangeIntent;
}

export interface DeleteManyDatasetLicencesResponse {
    result: Result;
}

export interface ListByLicenceCodeDatasetLicencesRequest {
    licence_code: string;
    scope: Scope;
    offset: number;
    limit: number;
    order: Order;
    filter: DatasetLicencesFilter | null;
}

export interface ListByLicenceCodeDatasetLicencesResponse {
    result: Result;
    dataset_licences: DatasetLicence[];
    total: number;
}

export const subjects = {
    list_dataset_licences_request: 'dq.v1.dataset_licences.list',
    get_dataset_licence_request: 'dq.v1.dataset_licences.get',
    get_many_dataset_licences_request: 'dq.v1.dataset_licences.get_many',
    put_dataset_licence_request: 'dq.v1.dataset_licences.put',
    put_many_dataset_licences_request: 'dq.v1.dataset_licences.put_many',
    delete_dataset_licence_request: 'dq.v1.dataset_licences.delete',
    delete_many_dataset_licences_request: 'dq.v1.dataset_licences.delete_many',
    list_by_licence_code_dataset_licences_request: 'dq.v1.dataset_licences.list_by_licence_code',
} as const;
/**
 * Whether a message needs an established session first. An operation that
 * produces the session cannot present one, so a client reads this rather than
 * assuming every call carries a token.
 */
export const requiresSession = {
    list_dataset_licences_request: true,
    get_dataset_licence_request: true,
    get_many_dataset_licences_request: true,
    put_dataset_licence_request: true,
    put_many_dataset_licences_request: true,
    delete_dataset_licence_request: true,
    delete_many_dataset_licences_request: true,
    list_by_licence_code_dataset_licences_request: true,
} as const;
