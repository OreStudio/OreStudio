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
import type { PartyFixing } from '../domain/party_fixing.js';
import type { Order } from '../../../utility/protocol.js';
import type { Result } from '../../../utility/protocol.js';
import type { Scope } from '../../../utility/protocol.js';

export interface PartyFixingKey {
    id: string;
}

export interface PartyFixingLookup {
    key: PartyFixingKey;
    party_fixing: PartyFixing | null;
}

export interface PartyFixingsFilter {
    request_id: string | null;
    party_id: string | null;
    oresmd_uri: string | null;
    reason_code: string | null;
    id_one_of: string[] | null;
    request_id_one_of: string[] | null;
    party_id_one_of: string[] | null;
    oresmd_uri_one_of: string[] | null;
    reason_code_one_of: string[] | null;
}

export interface PartyFixingEvent {
    event_id: string;
    key: PartyFixingKey;
    action: string;
    version: number;
    occurred_at: string;
    correlation_id: string | null;
}

export interface PartyFixingVersionKey {
    party_fixing: PartyFixingKey;
    version: number;
}

export interface PartyFixingVersionsFilter {
    version: number | null;
    from_version: number | null;
    to_version: number | null;
}

export interface ListPartyFixingsRequest {
    offset: number;
    limit: number;
    order: Order;
    filter: PartyFixingsFilter | null;
    as_of: string | null;
}

export interface ListPartyFixingsResponse {
    result: Result;
    party_fixings: PartyFixing[];
    total: number;
}

export interface GetPartyFixingRequest {
    key: PartyFixingKey;
}

export interface GetPartyFixingResponse {
    result: Result;
    party_fixing: PartyFixing | null;
}

export interface GetManyPartyFixingsRequest {
    keys: PartyFixingKey[];
}

export interface GetManyPartyFixingsResponse {
    result: Result;
    entries: PartyFixingLookup[];
}

export interface ListByRequestIdPartyFixingsRequest {
    request_id: string;
    scope: Scope;
    offset: number;
    limit: number;
    order: Order;
    filter: PartyFixingsFilter | null;
}

export interface ListByRequestIdPartyFixingsResponse {
    result: Result;
    party_fixings: PartyFixing[];
    total: number;
}

export interface ListPartyFixingVersionsRequest {
    key: PartyFixingKey;
    offset: number;
    limit: number;
    order: Order;
    filter: PartyFixingVersionsFilter | null;
}

export interface ListPartyFixingVersionsResponse {
    result: Result;
    versions: PartyFixing[];
    total: number;
}

export interface GetPartyFixingVersionRequest {
    key: PartyFixingVersionKey;
}

export interface GetPartyFixingVersionResponse {
    result: Result;
    version: PartyFixing | null;
}

export const subjects = {
    list_party_fixings_request: 'marketdata.v1.party_fixings.list',
    get_party_fixing_request: 'marketdata.v1.party_fixings.get',
    get_many_party_fixings_request: 'marketdata.v1.party_fixings.get_many',
    list_by_request_id_party_fixings_request: 'marketdata.v1.party_fixings.list_by_request_id',
    list_party_fixing_versions_request: 'marketdata.v1.party_fixings_versions.list',
    get_party_fixing_version_request: 'marketdata.v1.party_fixings_versions.get',
} as const;
/**
 * Whether a message needs an established session first. An operation that
 * produces the session cannot present one, so a client reads this rather than
 * assuming every call carries a token.
 */
export const requiresSession = {
    list_party_fixings_request: true,
    get_party_fixing_request: true,
    get_many_party_fixings_request: true,
    list_by_request_id_party_fixings_request: true,
    list_party_fixing_versions_request: true,
    get_party_fixing_version_request: true,
} as const;

/**
 * The subjects this resource's changes are announced on. One payload is
 * addressed by three subjects, because the last segment is the action the
 * payload reports.
 */
export const eventSubjects = {
    created: 'marketdata.v1.events.party_fixings.created',
    updated: 'marketdata.v1.events.party_fixings.updated',
    deleted: 'marketdata.v1.events.party_fixings.deleted',
} as const;
