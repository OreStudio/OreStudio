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
import type { PartyFixingWithdrawal } from '../domain/party_fixing_withdrawal.js';
import type { Order } from '../../../utility/protocol.js';
import type { Result } from '../../../utility/protocol.js';
import type { Scope } from '../../../utility/protocol.js';

export interface PartyFixingWithdrawalKey {
    id: string;
}

export interface PartyFixingWithdrawalLookup {
    key: PartyFixingWithdrawalKey;
    party_fixing_withdrawal: PartyFixingWithdrawal | null;
}

export interface PartyFixingWithdrawalsFilter {
    request_id: string | null;
    fixing_request_id: string | null;
    reason_code: string | null;
    id_one_of: string[] | null;
    request_id_one_of: string[] | null;
    fixing_request_id_one_of: string[] | null;
    reason_code_one_of: string[] | null;
}

export interface PartyFixingWithdrawalEvent {
    event_id: string;
    key: PartyFixingWithdrawalKey;
    action: string;
    version: number;
    occurred_at: string;
    correlation_id: string | null;
}

export interface PartyFixingWithdrawalVersionKey {
    party_fixing_withdrawal: PartyFixingWithdrawalKey;
    version: number;
}

export interface PartyFixingWithdrawalVersionsFilter {
    version: number | null;
    from_version: number | null;
    to_version: number | null;
}

export interface ListPartyFixingWithdrawalsRequest {
    offset: number;
    limit: number;
    order: Order;
    filter: PartyFixingWithdrawalsFilter | null;
    as_of: string | null;
}

export interface ListPartyFixingWithdrawalsResponse {
    result: Result;
    party_fixing_withdrawals: PartyFixingWithdrawal[];
    total: number;
}

export interface GetPartyFixingWithdrawalRequest {
    key: PartyFixingWithdrawalKey;
}

export interface GetPartyFixingWithdrawalResponse {
    result: Result;
    party_fixing_withdrawal: PartyFixingWithdrawal | null;
}

export interface GetManyPartyFixingWithdrawalsRequest {
    keys: PartyFixingWithdrawalKey[];
}

export interface GetManyPartyFixingWithdrawalsResponse {
    result: Result;
    entries: PartyFixingWithdrawalLookup[];
}

export interface ListByRequestIdPartyFixingWithdrawalsRequest {
    request_id: string;
    scope: Scope;
    offset: number;
    limit: number;
    order: Order;
    filter: PartyFixingWithdrawalsFilter | null;
}

export interface ListByRequestIdPartyFixingWithdrawalsResponse {
    result: Result;
    party_fixing_withdrawals: PartyFixingWithdrawal[];
    total: number;
}

export interface ListPartyFixingWithdrawalVersionsRequest {
    key: PartyFixingWithdrawalKey;
    offset: number;
    limit: number;
    order: Order;
    filter: PartyFixingWithdrawalVersionsFilter | null;
}

export interface ListPartyFixingWithdrawalVersionsResponse {
    result: Result;
    versions: PartyFixingWithdrawal[];
    total: number;
}

export interface GetPartyFixingWithdrawalVersionRequest {
    key: PartyFixingWithdrawalVersionKey;
}

export interface GetPartyFixingWithdrawalVersionResponse {
    result: Result;
    version: PartyFixingWithdrawal | null;
}

export const subjects = {
    list_party_fixing_withdrawals_request: 'marketdata.v1.party_fixing_withdrawals.list',
    get_party_fixing_withdrawal_request: 'marketdata.v1.party_fixing_withdrawals.get',
    get_many_party_fixing_withdrawals_request: 'marketdata.v1.party_fixing_withdrawals.get_many',
    list_by_request_id_party_fixing_withdrawals_request:
        'marketdata.v1.party_fixing_withdrawals.list_by_request_id',
    list_party_fixing_withdrawal_versions_request:
        'marketdata.v1.party_fixing_withdrawals_versions.list',
    get_party_fixing_withdrawal_version_request:
        'marketdata.v1.party_fixing_withdrawals_versions.get',
} as const;
/**
 * Whether a message needs an established session first. An operation that
 * produces the session cannot present one, so a client reads this rather than
 * assuming every call carries a token.
 */
export const requiresSession = {
    list_party_fixing_withdrawals_request: true,
    get_party_fixing_withdrawal_request: true,
    get_many_party_fixing_withdrawals_request: true,
    list_by_request_id_party_fixing_withdrawals_request: true,
    list_party_fixing_withdrawal_versions_request: true,
    get_party_fixing_withdrawal_version_request: true,
} as const;

/**
 * The subjects this resource's changes are announced on. One payload is
 * addressed by three subjects, because the last segment is the action the
 * payload reports.
 */
export const eventSubjects = {
    created: 'marketdata.v1.events.party_fixing_withdrawals.created',
    updated: 'marketdata.v1.events.party_fixing_withdrawals.updated',
    deleted: 'marketdata.v1.events.party_fixing_withdrawals.deleted',
} as const;
