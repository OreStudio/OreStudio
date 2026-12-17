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
import type { BookChange } from '../domain/book_change.js';
import type { Order } from '../../../utility/protocol.js';
import type { Result } from '../../../utility/protocol.js';
import type { Scope } from '../../../utility/protocol.js';

export interface BookChangeKey {
    id: string;
}

export interface BookChangeLookup {
    key: BookChangeKey;
    book_change: BookChange | null;
}

export interface BookChangesFilter {
    request_id: string | null;
    book_status: string | null;
    id_one_of: string[] | null;
    request_id_one_of: string[] | null;
    book_status_one_of: string[] | null;
    search: string | null;
}

export interface BookChangeEvent {
    event_id: string;
    key: BookChangeKey;
    action: string;
    version: number;
    occurred_at: string;
    correlation_id: string | null;
}

export interface BookChangeVersionKey {
    book_change: BookChangeKey;
    version: number;
}

export interface BookChangeVersionsFilter {
    version: number | null;
    from_version: number | null;
    to_version: number | null;
}

export interface ListBookChangesRequest {
    offset: number;
    limit: number;
    order: Order;
    filter: BookChangesFilter | null;
    as_of: string | null;
}

export interface ListBookChangesResponse {
    result: Result;
    book_changes: BookChange[];
    total: number;
}

export interface GetBookChangeRequest {
    key: BookChangeKey;
}

export interface GetBookChangeResponse {
    result: Result;
    book_change: BookChange | null;
}

export interface GetManyBookChangesRequest {
    keys: BookChangeKey[];
}

export interface GetManyBookChangesResponse {
    result: Result;
    entries: BookChangeLookup[];
}

export interface ListByRequestIdBookChangesRequest {
    request_id: string;
    scope: Scope;
    offset: number;
    limit: number;
    order: Order;
    filter: BookChangesFilter | null;
}

export interface ListByRequestIdBookChangesResponse {
    result: Result;
    book_changes: BookChange[];
    total: number;
}

export interface ListBookChangeVersionsRequest {
    key: BookChangeKey;
    offset: number;
    limit: number;
    order: Order;
    filter: BookChangeVersionsFilter | null;
}

export interface ListBookChangeVersionsResponse {
    result: Result;
    versions: BookChange[];
    total: number;
}

export interface GetBookChangeVersionRequest {
    key: BookChangeVersionKey;
}

export interface GetBookChangeVersionResponse {
    result: Result;
    version: BookChange | null;
}

export const subjects = {
    list_book_changes_request: 'refdata.v1.book_changes.list',
    get_book_change_request: 'refdata.v1.book_changes.get',
    get_many_book_changes_request: 'refdata.v1.book_changes.get_many',
    list_by_request_id_book_changes_request: 'refdata.v1.book_changes.list_by_request_id',
    list_book_change_versions_request: 'refdata.v1.book_changes_versions.list',
    get_book_change_version_request: 'refdata.v1.book_changes_versions.get',
} as const;
/**
 * Whether a message needs an established session first. An operation that
 * produces the session cannot present one, so a client reads this rather than
 * assuming every call carries a token.
 */
export const requiresSession = {
    list_book_changes_request: true,
    get_book_change_request: true,
    get_many_book_changes_request: true,
    list_by_request_id_book_changes_request: true,
    list_book_change_versions_request: true,
    get_book_change_version_request: true,
} as const;

/**
 * The subjects this resource's changes are announced on. One payload is
 * addressed by three subjects, because the last segment is the action the
 * payload reports.
 */
export const eventSubjects = {
    created: 'refdata.v1.events.book_changes.created',
    updated: 'refdata.v1.events.book_changes.updated',
    deleted: 'refdata.v1.events.book_changes.deleted',
} as const;
