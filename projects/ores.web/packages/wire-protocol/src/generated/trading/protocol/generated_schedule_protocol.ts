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
import type { GeneratedSchedule } from '../domain/generated_schedule.js';
import type { ChangeIntent } from '../../../utility/protocol.js';
import type { Order } from '../../../utility/protocol.js';
import type { Precondition } from '../../../utility/protocol.js';
import type { Result } from '../../../utility/protocol.js';
import type { Scope } from '../../../utility/protocol.js';

export interface GeneratedScheduleKey {
    trade_id: string;
    owner_role: string;
    owner_number: number;
    generated_kind: string;
}

export interface GeneratedScheduleWrite {
    trade_id: string;
    owner_role: string;
    owner_number: number;
    generated_kind: string;
    source_schedule_role: string;
    source_sequence_number: number;
    horizon_first: string;
    horizon_last: string;
    calendar_codes: string;
    computed_at: string;
    is_stale: boolean;
}

export interface GeneratedScheduleChange {
    write: GeneratedScheduleWrite;
    precondition: Precondition;
}

export interface GeneratedScheduleRemoval {
    key: GeneratedScheduleKey;
    precondition: Precondition;
}

export interface GeneratedScheduleLookup {
    key: GeneratedScheduleKey;
    generated_schedule: GeneratedSchedule | null;
}

export interface GeneratedSchedulesFilter {
    trade_id: string | null;
    trade_id_one_of: string[] | null;
}

export interface GeneratedScheduleEvent {
    event_id: string;
    key: GeneratedScheduleKey;
    action: string;
    version: number;
    occurred_at: string;
    correlation_id: string | null;
}

export interface GeneratedScheduleVersionKey {
    generated_schedule: GeneratedScheduleKey;
    version: number;
}

export interface GeneratedScheduleVersionsFilter {
    version: number | null;
    from_version: number | null;
    to_version: number | null;
}

export interface ListGeneratedSchedulesRequest {
    offset: number;
    limit: number;
    order: Order;
    filter: GeneratedSchedulesFilter | null;
    as_of: string | null;
}

export interface ListGeneratedSchedulesResponse {
    result: Result;
    generated_schedules: GeneratedSchedule[];
    total: number;
}

export interface GetGeneratedScheduleRequest {
    key: GeneratedScheduleKey;
}

export interface GetGeneratedScheduleResponse {
    result: Result;
    generated_schedule: GeneratedSchedule | null;
}

export interface GetManyGeneratedSchedulesRequest {
    keys: GeneratedScheduleKey[];
}

export interface GetManyGeneratedSchedulesResponse {
    result: Result;
    entries: GeneratedScheduleLookup[];
}

export interface PutGeneratedScheduleRequest {
    change: GeneratedScheduleChange;
    intent: ChangeIntent;
}

export interface PutGeneratedScheduleResponse {
    result: Result;
    generated_schedule: GeneratedSchedule | null;
}

export interface PutManyGeneratedSchedulesRequest {
    changes: GeneratedScheduleChange[];
    intent: ChangeIntent;
}

export interface PutManyGeneratedSchedulesResponse {
    result: Result;
    generated_schedules: GeneratedSchedule[];
}

export interface DeleteGeneratedScheduleRequest {
    removal: GeneratedScheduleRemoval;
    intent: ChangeIntent;
}

export interface DeleteGeneratedScheduleResponse {
    result: Result;
}

export interface DeleteManyGeneratedSchedulesRequest {
    removals: GeneratedScheduleRemoval[];
    intent: ChangeIntent;
}

export interface DeleteManyGeneratedSchedulesResponse {
    result: Result;
}

export interface ListByTradeIdGeneratedSchedulesRequest {
    trade_id: string;
    scope: Scope;
    offset: number;
    limit: number;
    order: Order;
    filter: GeneratedSchedulesFilter | null;
}

export interface ListByTradeIdGeneratedSchedulesResponse {
    result: Result;
    generated_schedules: GeneratedSchedule[];
    total: number;
}

export interface ListGeneratedScheduleVersionsRequest {
    key: GeneratedScheduleKey;
    offset: number;
    limit: number;
    order: Order;
    filter: GeneratedScheduleVersionsFilter | null;
}

export interface ListGeneratedScheduleVersionsResponse {
    result: Result;
    versions: GeneratedSchedule[];
    total: number;
}

export interface GetGeneratedScheduleVersionRequest {
    key: GeneratedScheduleVersionKey;
}

export interface GetGeneratedScheduleVersionResponse {
    result: Result;
    version: GeneratedSchedule | null;
}

export const subjects = {
    list_generated_schedules_request: 'trading.v1.generated_schedules.list',
    get_generated_schedule_request: 'trading.v1.generated_schedules.get',
    get_many_generated_schedules_request: 'trading.v1.generated_schedules.get_many',
    put_generated_schedule_request: 'trading.v1.generated_schedules.put',
    put_many_generated_schedules_request: 'trading.v1.generated_schedules.put_many',
    delete_generated_schedule_request: 'trading.v1.generated_schedules.delete',
    delete_many_generated_schedules_request: 'trading.v1.generated_schedules.delete_many',
    list_by_trade_id_generated_schedules_request: 'trading.v1.generated_schedules.list_by_trade_id',
    list_generated_schedule_versions_request: 'trading.v1.generated_schedules_versions.list',
    get_generated_schedule_version_request: 'trading.v1.generated_schedules_versions.get',
} as const;
/**
 * Whether a message needs an established session first. An operation that
 * produces the session cannot present one, so a client reads this rather than
 * assuming every call carries a token.
 */
export const requiresSession = {
    list_generated_schedules_request: true,
    get_generated_schedule_request: true,
    get_many_generated_schedules_request: true,
    put_generated_schedule_request: true,
    put_many_generated_schedules_request: true,
    delete_generated_schedule_request: true,
    delete_many_generated_schedules_request: true,
    list_by_trade_id_generated_schedules_request: true,
    list_generated_schedule_versions_request: true,
    get_generated_schedule_version_request: true,
} as const;

/**
 * The subjects this resource's changes are announced on. One payload is
 * addressed by three subjects, because the last segment is the action the
 * payload reports.
 */
export const eventSubjects = {
    created: 'trading.v1.events.generated_schedules.created',
    updated: 'trading.v1.events.generated_schedules.updated',
    deleted: 'trading.v1.events.generated_schedules.deleted',
} as const;
