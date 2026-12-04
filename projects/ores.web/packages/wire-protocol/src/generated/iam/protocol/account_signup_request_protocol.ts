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
import type { AccountSignupRequest } from '../domain/account_signup_request.js';
import type { ChangeIntent } from '../../../utility/protocol.js';
import type { Order } from '../../../utility/protocol.js';
import type { Precondition } from '../../../utility/protocol.js';
import type { Result } from '../../../utility/protocol.js';
import type { Scope } from '../../../utility/protocol.js';

export interface AccountSignupRequestKey {
    request_id: string;
}

export interface AccountSignupRequestWrite {
    request_id: string;
    account_id: string;
}

export interface AccountSignupRequestChange {
    write: AccountSignupRequestWrite;
    precondition: Precondition;
}

export interface AccountSignupRequestRemoval {
    key: AccountSignupRequestKey;
    precondition: Precondition;
}

export interface AccountSignupRequestLookup {
    key: AccountSignupRequestKey;
    account_signup_request: AccountSignupRequest | null;
}

export interface AccountSignupRequestsFilter {
    account_id: string | null;
    request_id_one_of: string[] | null;
    account_id_one_of: string[] | null;
}

export interface AccountSignupRequestEvent {
    event_id: string;
    key: AccountSignupRequestKey;
    action: string;
    version: number;
    occurred_at: string;
    correlation_id: string | null;
}

export interface AccountSignupRequestVersionKey {
    account_signup_request: AccountSignupRequestKey;
    version: number;
}

export interface AccountSignupRequestVersionsFilter {
    version: number | null;
    from_version: number | null;
    to_version: number | null;
}

export interface ListAccountSignupRequestsRequest {
    offset: number;
    limit: number;
    order: Order;
    filter: AccountSignupRequestsFilter | null;
    as_of: string | null;
}

export interface ListAccountSignupRequestsResponse {
    result: Result;
    account_signup_requests: AccountSignupRequest[];
    total: number;
}

export interface GetAccountSignupRequestRequest {
    key: AccountSignupRequestKey;
}

export interface GetAccountSignupRequestResponse {
    result: Result;
    account_signup_request: AccountSignupRequest | null;
}

export interface GetManyAccountSignupRequestsRequest {
    keys: AccountSignupRequestKey[];
}

export interface GetManyAccountSignupRequestsResponse {
    result: Result;
    entries: AccountSignupRequestLookup[];
}

export interface PutAccountSignupRequestRequest {
    change: AccountSignupRequestChange;
    intent: ChangeIntent;
}

export interface PutAccountSignupRequestResponse {
    result: Result;
    account_signup_request: AccountSignupRequest | null;
}

export interface PutManyAccountSignupRequestsRequest {
    changes: AccountSignupRequestChange[];
    intent: ChangeIntent;
}

export interface PutManyAccountSignupRequestsResponse {
    result: Result;
    account_signup_requests: AccountSignupRequest[];
}

export interface DeleteAccountSignupRequestRequest {
    removal: AccountSignupRequestRemoval;
    intent: ChangeIntent;
}

export interface DeleteAccountSignupRequestResponse {
    result: Result;
}

export interface DeleteManyAccountSignupRequestsRequest {
    removals: AccountSignupRequestRemoval[];
    intent: ChangeIntent;
}

export interface DeleteManyAccountSignupRequestsResponse {
    result: Result;
}

export interface ListByAccountIdAccountSignupRequestsRequest {
    account_id: string;
    scope: Scope;
    offset: number;
    limit: number;
    order: Order;
    filter: AccountSignupRequestsFilter | null;
}

export interface ListByAccountIdAccountSignupRequestsResponse {
    result: Result;
    account_signup_requests: AccountSignupRequest[];
    total: number;
}

export interface ListAccountSignupRequestVersionsRequest {
    key: AccountSignupRequestKey;
    offset: number;
    limit: number;
    order: Order;
    filter: AccountSignupRequestVersionsFilter | null;
}

export interface ListAccountSignupRequestVersionsResponse {
    result: Result;
    versions: AccountSignupRequest[];
    total: number;
}

export interface GetAccountSignupRequestVersionRequest {
    key: AccountSignupRequestVersionKey;
}

export interface GetAccountSignupRequestVersionResponse {
    result: Result;
    version: AccountSignupRequest | null;
}

export const subjects = {
    list_account_signup_requests_request: 'iam.v1.account_signup_requests.list',
    get_account_signup_request_request: 'iam.v1.account_signup_requests.get',
    get_many_account_signup_requests_request: 'iam.v1.account_signup_requests.get_many',
    put_account_signup_request_request: 'iam.v1.account_signup_requests.put',
    put_many_account_signup_requests_request: 'iam.v1.account_signup_requests.put_many',
    delete_account_signup_request_request: 'iam.v1.account_signup_requests.delete',
    delete_many_account_signup_requests_request: 'iam.v1.account_signup_requests.delete_many',
    list_by_account_id_account_signup_requests_request:
        'iam.v1.account_signup_requests.list_by_account_id',
    list_account_signup_request_versions_request: 'iam.v1.account_signup_requests_versions.list',
    get_account_signup_request_version_request: 'iam.v1.account_signup_requests_versions.get',
} as const;
/**
 * Whether a message needs an established session first. An operation that
 * produces the session cannot present one, so a client reads this rather than
 * assuming every call carries a token.
 */
export const requiresSession = {
    list_account_signup_requests_request: true,
    get_account_signup_request_request: true,
    get_many_account_signup_requests_request: true,
    put_account_signup_request_request: true,
    put_many_account_signup_requests_request: true,
    delete_account_signup_request_request: true,
    delete_many_account_signup_requests_request: true,
    list_by_account_id_account_signup_requests_request: true,
    list_account_signup_request_versions_request: true,
    get_account_signup_request_version_request: true,
} as const;

/**
 * The subjects this resource's changes are announced on. One payload is
 * addressed by three subjects, because the last segment is the action the
 * payload reports.
 */
export const eventSubjects = {
    created: 'iam.v1.events.account_signup_requests.created',
    updated: 'iam.v1.events.account_signup_requests.updated',
    deleted: 'iam.v1.events.account_signup_requests.deleted',
} as const;
