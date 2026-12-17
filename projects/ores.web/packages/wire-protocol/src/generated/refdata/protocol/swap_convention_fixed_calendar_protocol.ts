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
import type { SwapConventionFixedCalendar } from '../domain/swap_convention_fixed_calendar.js';
import type { ChangeIntent } from '../../../utility/protocol.js';
import type { Order } from '../../../utility/protocol.js';
import type { Precondition } from '../../../utility/protocol.js';
import type { Result } from '../../../utility/protocol.js';

export interface SwapConventionFixedCalendarKey {
    id: string;
}

export interface SwapConventionFixedCalendarWrite {
    id: string;
    convention_id: string;
    calendar_code: string;
}

export interface SwapConventionFixedCalendarChange {
    write: SwapConventionFixedCalendarWrite;
    precondition: Precondition;
}

export interface SwapConventionFixedCalendarRemoval {
    key: SwapConventionFixedCalendarKey;
    precondition: Precondition;
}

export interface SwapConventionFixedCalendarLookup {
    key: SwapConventionFixedCalendarKey;
    swap_convention_fixed_calendar: SwapConventionFixedCalendar | null;
}

export interface SwapConventionFixedCalendarsFilter {
    id_one_of: string[] | null;
}

export interface SwapConventionFixedCalendarEvent {
    event_id: string;
    key: SwapConventionFixedCalendarKey;
    action: string;
    version: number;
    occurred_at: string;
    correlation_id: string | null;
}

export interface SwapConventionFixedCalendarVersionKey {
    swap_convention_fixed_calendar: SwapConventionFixedCalendarKey;
    version: number;
}

export interface SwapConventionFixedCalendarVersionsFilter {
    version: number | null;
    from_version: number | null;
    to_version: number | null;
}

export interface ListSwapConventionFixedCalendarsRequest {
    offset: number;
    limit: number;
    order: Order;
    filter: SwapConventionFixedCalendarsFilter | null;
    as_of: string | null;
}

export interface ListSwapConventionFixedCalendarsResponse {
    result: Result;
    swap_convention_fixed_calendars: SwapConventionFixedCalendar[];
    total: number;
}

export interface GetSwapConventionFixedCalendarRequest {
    key: SwapConventionFixedCalendarKey;
}

export interface GetSwapConventionFixedCalendarResponse {
    result: Result;
    swap_convention_fixed_calendar: SwapConventionFixedCalendar | null;
}

export interface GetManySwapConventionFixedCalendarsRequest {
    keys: SwapConventionFixedCalendarKey[];
}

export interface GetManySwapConventionFixedCalendarsResponse {
    result: Result;
    entries: SwapConventionFixedCalendarLookup[];
}

export interface PutSwapConventionFixedCalendarRequest {
    change: SwapConventionFixedCalendarChange;
    intent: ChangeIntent;
}

export interface PutSwapConventionFixedCalendarResponse {
    result: Result;
    swap_convention_fixed_calendar: SwapConventionFixedCalendar | null;
}

export interface PutManySwapConventionFixedCalendarsRequest {
    changes: SwapConventionFixedCalendarChange[];
    intent: ChangeIntent;
}

export interface PutManySwapConventionFixedCalendarsResponse {
    result: Result;
    swap_convention_fixed_calendars: SwapConventionFixedCalendar[];
}

export interface DeleteSwapConventionFixedCalendarRequest {
    removal: SwapConventionFixedCalendarRemoval;
    intent: ChangeIntent;
}

export interface DeleteSwapConventionFixedCalendarResponse {
    result: Result;
}

export interface DeleteManySwapConventionFixedCalendarsRequest {
    removals: SwapConventionFixedCalendarRemoval[];
    intent: ChangeIntent;
}

export interface DeleteManySwapConventionFixedCalendarsResponse {
    result: Result;
}

export interface ListSwapConventionFixedCalendarVersionsRequest {
    key: SwapConventionFixedCalendarKey;
    offset: number;
    limit: number;
    order: Order;
    filter: SwapConventionFixedCalendarVersionsFilter | null;
}

export interface ListSwapConventionFixedCalendarVersionsResponse {
    result: Result;
    versions: SwapConventionFixedCalendar[];
    total: number;
}

export interface GetSwapConventionFixedCalendarVersionRequest {
    key: SwapConventionFixedCalendarVersionKey;
}

export interface GetSwapConventionFixedCalendarVersionResponse {
    result: Result;
    version: SwapConventionFixedCalendar | null;
}

export const subjects = {
    list_swap_convention_fixed_calendars_request: 'refdata.v1.swap_convention_fixed_calendars.list',
    get_swap_convention_fixed_calendar_request: 'refdata.v1.swap_convention_fixed_calendars.get',
    get_many_swap_convention_fixed_calendars_request:
        'refdata.v1.swap_convention_fixed_calendars.get_many',
    put_swap_convention_fixed_calendar_request: 'refdata.v1.swap_convention_fixed_calendars.put',
    put_many_swap_convention_fixed_calendars_request:
        'refdata.v1.swap_convention_fixed_calendars.put_many',
    delete_swap_convention_fixed_calendar_request:
        'refdata.v1.swap_convention_fixed_calendars.delete',
    delete_many_swap_convention_fixed_calendars_request:
        'refdata.v1.swap_convention_fixed_calendars.delete_many',
    list_swap_convention_fixed_calendar_versions_request:
        'refdata.v1.swap_convention_fixed_calendars_versions.list',
    get_swap_convention_fixed_calendar_version_request:
        'refdata.v1.swap_convention_fixed_calendars_versions.get',
} as const;
/**
 * Whether a message needs an established session first. An operation that
 * produces the session cannot present one, so a client reads this rather than
 * assuming every call carries a token.
 */
export const requiresSession = {
    list_swap_convention_fixed_calendars_request: true,
    get_swap_convention_fixed_calendar_request: true,
    get_many_swap_convention_fixed_calendars_request: true,
    put_swap_convention_fixed_calendar_request: true,
    put_many_swap_convention_fixed_calendars_request: true,
    delete_swap_convention_fixed_calendar_request: true,
    delete_many_swap_convention_fixed_calendars_request: true,
    list_swap_convention_fixed_calendar_versions_request: true,
    get_swap_convention_fixed_calendar_version_request: true,
} as const;

/**
 * The subjects this resource's changes are announced on. One payload is
 * addressed by three subjects, because the last segment is the action the
 * payload reports.
 */
export const eventSubjects = {
    created: 'refdata.v1.events.swap_convention_fixed_calendars.created',
    updated: 'refdata.v1.events.swap_convention_fixed_calendars.updated',
    deleted: 'refdata.v1.events.swap_convention_fixed_calendars.deleted',
} as const;
