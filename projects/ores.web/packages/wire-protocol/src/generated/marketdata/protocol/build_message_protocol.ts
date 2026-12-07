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
import type { BuildMessage } from '../domain/build_message.js';
import type { Order } from '../../../utility/protocol.js';
import type { Result } from '../../../utility/protocol.js';

export interface BuildMessageKey {
    id: string;
}

export interface BuildMessageLookup {
    key: BuildMessageKey;
    build_message: BuildMessage | null;
}

export interface BuildMessagesFilter {
    party_id: string | null;
    kind_code: string | null;
    subject_key: string | null;
    built_at: string | null;
    as_of: string | null;
    id_one_of: string[] | null;
    party_id_one_of: string[] | null;
    kind_code_one_of: string[] | null;
    subject_key_one_of: string[] | null;
    built_at_one_of: string[] | null;
    as_of_one_of: string[] | null;
    built_at_from: string | null;
    built_at_to: string | null;
    as_of_from: string | null;
    as_of_to: string | null;
}

export interface BuildMessageEvent {
    event_id: string;
    key: BuildMessageKey;
    action: string;
    version: number;
    occurred_at: string;
    correlation_id: string | null;
}

export interface BuildMessageVersionKey {
    build_message: BuildMessageKey;
    version: number;
}

export interface BuildMessageVersionsFilter {
    version: number | null;
    from_version: number | null;
    to_version: number | null;
}

export interface ListBuildMessagesRequest {
    offset: number;
    limit: number;
    order: Order;
    filter: BuildMessagesFilter | null;
    as_of: string | null;
}

export interface ListBuildMessagesResponse {
    result: Result;
    messages: BuildMessage[];
    total: number;
}

export interface GetBuildMessageRequest {
    key: BuildMessageKey;
}

export interface GetBuildMessageResponse {
    result: Result;
    build_message: BuildMessage | null;
}

export interface GetManyBuildMessagesRequest {
    keys: BuildMessageKey[];
}

export interface GetManyBuildMessagesResponse {
    result: Result;
    entries: BuildMessageLookup[];
}

export interface ListBuildMessageVersionsRequest {
    key: BuildMessageKey;
    offset: number;
    limit: number;
    order: Order;
    filter: BuildMessageVersionsFilter | null;
}

export interface ListBuildMessageVersionsResponse {
    result: Result;
    versions: BuildMessage[];
    total: number;
}

export interface GetBuildMessageVersionRequest {
    key: BuildMessageVersionKey;
}

export interface GetBuildMessageVersionResponse {
    result: Result;
    version: BuildMessage | null;
}

export const subjects = {
    list_build_messages_request: 'marketdata.v1.build_messages.list',
    get_build_message_request: 'marketdata.v1.build_messages.get',
    get_many_build_messages_request: 'marketdata.v1.build_messages.get_many',
    list_build_message_versions_request: 'marketdata.v1.build_messages_versions.list',
    get_build_message_version_request: 'marketdata.v1.build_messages_versions.get',
} as const;
/**
 * Whether a message needs an established session first. An operation that
 * produces the session cannot present one, so a client reads this rather than
 * assuming every call carries a token.
 */
export const requiresSession = {
    list_build_messages_request: true,
    get_build_message_request: true,
    get_many_build_messages_request: true,
    list_build_message_versions_request: true,
    get_build_message_version_request: true,
} as const;

/**
 * The subjects this resource's changes are announced on. One payload is
 * addressed by three subjects, because the last segment is the action the
 * payload reports.
 */
export const eventSubjects = {
    created: 'marketdata.v1.events.build_messages.created',
    updated: 'marketdata.v1.events.build_messages.updated',
    deleted: 'marketdata.v1.events.build_messages.deleted',
} as const;
