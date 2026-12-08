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
import type { GeneratedScheduleDate } from '../domain/generated_schedule_date.js';
import type { ChangeIntent } from '../../../utility/protocol.js';
import type { Order } from '../../../utility/protocol.js';
import type { Precondition } from '../../../utility/protocol.js';
import type { Result } from '../../../utility/protocol.js';
import type { Scope } from '../../../utility/protocol.js';

export interface GeneratedScheduleDateKey {
    trade_id: string;
    owner_role: string;
    owner_number: number;
    generated_kind: string;
    sequence_number: number;
}

export interface GeneratedScheduleDateWrite {
    trade_id: string;
    owner_role: string;
    owner_number: number;
    generated_kind: string;
    sequence_number: number;
    schedule_date: string;
    is_regular: boolean | null;
}

export interface GeneratedScheduleDateChange {
    write: GeneratedScheduleDateWrite;
    precondition: Precondition;
}

export interface GeneratedScheduleDateRemoval {
    key: GeneratedScheduleDateKey;
    precondition: Precondition;
}

export interface GeneratedScheduleDateLookup {
    key: GeneratedScheduleDateKey;
    generated_schedule_date: GeneratedScheduleDate | null;
}

export interface GeneratedScheduleDatesFilter {
    trade_id: string | null;
    trade_id_one_of: string[] | null;
}

export interface GeneratedScheduleDateEvent {
    event_id: string;
    key: GeneratedScheduleDateKey;
    action: string;
    version: number;
    occurred_at: string;
    correlation_id: string | null;
}

export interface GeneratedScheduleDateVersionKey {
    generated_schedule_date: GeneratedScheduleDateKey;
    version: number;
}

export interface GeneratedScheduleDateVersionsFilter {
    version: number | null;
    from_version: number | null;
    to_version: number | null;
}

export interface ListGeneratedScheduleDatesRequest {
    offset: number;
    limit: number;
    order: Order;
    filter: GeneratedScheduleDatesFilter | null;
    as_of: string | null;
}

export interface ListGeneratedScheduleDatesResponse {
    result: Result;
    generated_schedule_dates: GeneratedScheduleDate[];
    total: number;
}

export interface GetGeneratedScheduleDateRequest {
    key: GeneratedScheduleDateKey;
}

export interface GetGeneratedScheduleDateResponse {
    result: Result;
    generated_schedule_date: GeneratedScheduleDate | null;
}

export interface GetManyGeneratedScheduleDatesRequest {
    keys: GeneratedScheduleDateKey[];
}

export interface GetManyGeneratedScheduleDatesResponse {
    result: Result;
    entries: GeneratedScheduleDateLookup[];
}

export interface PutGeneratedScheduleDateRequest {
    change: GeneratedScheduleDateChange;
    intent: ChangeIntent;
}

export interface PutGeneratedScheduleDateResponse {
    result: Result;
    generated_schedule_date: GeneratedScheduleDate | null;
}

export interface PutManyGeneratedScheduleDatesRequest {
    changes: GeneratedScheduleDateChange[];
    intent: ChangeIntent;
}

export interface PutManyGeneratedScheduleDatesResponse {
    result: Result;
    generated_schedule_dates: GeneratedScheduleDate[];
}

export interface DeleteGeneratedScheduleDateRequest {
    removal: GeneratedScheduleDateRemoval;
    intent: ChangeIntent;
}

export interface DeleteGeneratedScheduleDateResponse {
    result: Result;
}

export interface DeleteManyGeneratedScheduleDatesRequest {
    removals: GeneratedScheduleDateRemoval[];
    intent: ChangeIntent;
}

export interface DeleteManyGeneratedScheduleDatesResponse {
    result: Result;
}

export interface ListByTradeIdGeneratedScheduleDatesRequest {
    trade_id: string;
    scope: Scope;
    offset: number;
    limit: number;
    order: Order;
    filter: GeneratedScheduleDatesFilter | null;
}

export interface ListByTradeIdGeneratedScheduleDatesResponse {
    result: Result;
    generated_schedule_dates: GeneratedScheduleDate[];
    total: number;
}

export interface ListGeneratedScheduleDateVersionsRequest {
    key: GeneratedScheduleDateKey;
    offset: number;
    limit: number;
    order: Order;
    filter: GeneratedScheduleDateVersionsFilter | null;
}

export interface ListGeneratedScheduleDateVersionsResponse {
    result: Result;
    versions: GeneratedScheduleDate[];
    total: number;
}

export interface GetGeneratedScheduleDateVersionRequest {
    key: GeneratedScheduleDateVersionKey;
}

export interface GetGeneratedScheduleDateVersionResponse {
    result: Result;
    version: GeneratedScheduleDate | null;
}

export const subjects = {
    list_generated_schedule_dates_request: 'trading.v1.generated_schedule_dates.list',
    get_generated_schedule_date_request: 'trading.v1.generated_schedule_dates.get',
    get_many_generated_schedule_dates_request: 'trading.v1.generated_schedule_dates.get_many',
    put_generated_schedule_date_request: 'trading.v1.generated_schedule_dates.put',
    put_many_generated_schedule_dates_request: 'trading.v1.generated_schedule_dates.put_many',
    delete_generated_schedule_date_request: 'trading.v1.generated_schedule_dates.delete',
    delete_many_generated_schedule_dates_request: 'trading.v1.generated_schedule_dates.delete_many',
    list_by_trade_id_generated_schedule_dates_request:
        'trading.v1.generated_schedule_dates.list_by_trade_id',
    list_generated_schedule_date_versions_request:
        'trading.v1.generated_schedule_dates_versions.list',
    get_generated_schedule_date_version_request: 'trading.v1.generated_schedule_dates_versions.get',
} as const;
/**
 * Whether a message needs an established session first. An operation that
 * produces the session cannot present one, so a client reads this rather than
 * assuming every call carries a token.
 */
export const requiresSession = {
    list_generated_schedule_dates_request: true,
    get_generated_schedule_date_request: true,
    get_many_generated_schedule_dates_request: true,
    put_generated_schedule_date_request: true,
    put_many_generated_schedule_dates_request: true,
    delete_generated_schedule_date_request: true,
    delete_many_generated_schedule_dates_request: true,
    list_by_trade_id_generated_schedule_dates_request: true,
    list_generated_schedule_date_versions_request: true,
    get_generated_schedule_date_version_request: true,
} as const;

/**
 * The subjects this resource's changes are announced on. One payload is
 * addressed by three subjects, because the last segment is the action the
 * payload reports.
 */
export const eventSubjects = {
    created: 'trading.v1.events.generated_schedule_dates.created',
    updated: 'trading.v1.events.generated_schedule_dates.updated',
    deleted: 'trading.v1.events.generated_schedule_dates.deleted',
} as const;
