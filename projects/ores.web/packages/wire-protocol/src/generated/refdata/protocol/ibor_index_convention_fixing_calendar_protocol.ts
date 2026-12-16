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
import type { IborIndexConventionFixingCalendar } from '../domain/ibor_index_convention_fixing_calendar.js';
import type { ChangeIntent } from '../../../utility/protocol.js';
import type { Order } from '../../../utility/protocol.js';
import type { Precondition } from '../../../utility/protocol.js';
import type { Result } from '../../../utility/protocol.js';

export interface IborIndexConventionFixingCalendarKey {
    id: string;
}

export interface IborIndexConventionFixingCalendarWrite {
    id: string;
    convention_id: string;
    calendar_code: string;
}

export interface IborIndexConventionFixingCalendarChange {
    write: IborIndexConventionFixingCalendarWrite;
    precondition: Precondition;
}

export interface IborIndexConventionFixingCalendarRemoval {
    key: IborIndexConventionFixingCalendarKey;
    precondition: Precondition;
}

export interface IborIndexConventionFixingCalendarLookup {
    key: IborIndexConventionFixingCalendarKey;
    ibor_index_convention_fixing_calendar: IborIndexConventionFixingCalendar | null;
}

export interface IborIndexConventionFixingCalendarsFilter {
    id_one_of: string[] | null;
}

export interface IborIndexConventionFixingCalendarEvent {
    event_id: string;
    key: IborIndexConventionFixingCalendarKey;
    action: string;
    version: number;
    occurred_at: string;
    correlation_id: string | null;
}

export interface IborIndexConventionFixingCalendarVersionKey {
    ibor_index_convention_fixing_calendar: IborIndexConventionFixingCalendarKey;
    version: number;
}

export interface IborIndexConventionFixingCalendarVersionsFilter {
    version: number | null;
    from_version: number | null;
    to_version: number | null;
}

export interface ListIborIndexConventionFixingCalendarsRequest {
    offset: number;
    limit: number;
    order: Order;
    filter: IborIndexConventionFixingCalendarsFilter | null;
    as_of: string | null;
}

export interface ListIborIndexConventionFixingCalendarsResponse {
    result: Result;
    ibor_index_convention_fixing_calendars: IborIndexConventionFixingCalendar[];
    total: number;
}

export interface GetIborIndexConventionFixingCalendarRequest {
    key: IborIndexConventionFixingCalendarKey;
}

export interface GetIborIndexConventionFixingCalendarResponse {
    result: Result;
    ibor_index_convention_fixing_calendar: IborIndexConventionFixingCalendar | null;
}

export interface GetManyIborIndexConventionFixingCalendarsRequest {
    keys: IborIndexConventionFixingCalendarKey[];
}

export interface GetManyIborIndexConventionFixingCalendarsResponse {
    result: Result;
    entries: IborIndexConventionFixingCalendarLookup[];
}

export interface PutIborIndexConventionFixingCalendarRequest {
    change: IborIndexConventionFixingCalendarChange;
    intent: ChangeIntent;
}

export interface PutIborIndexConventionFixingCalendarResponse {
    result: Result;
    ibor_index_convention_fixing_calendar: IborIndexConventionFixingCalendar | null;
}

export interface PutManyIborIndexConventionFixingCalendarsRequest {
    changes: IborIndexConventionFixingCalendarChange[];
    intent: ChangeIntent;
}

export interface PutManyIborIndexConventionFixingCalendarsResponse {
    result: Result;
    ibor_index_convention_fixing_calendars: IborIndexConventionFixingCalendar[];
}

export interface DeleteIborIndexConventionFixingCalendarRequest {
    removal: IborIndexConventionFixingCalendarRemoval;
    intent: ChangeIntent;
}

export interface DeleteIborIndexConventionFixingCalendarResponse {
    result: Result;
}

export interface DeleteManyIborIndexConventionFixingCalendarsRequest {
    removals: IborIndexConventionFixingCalendarRemoval[];
    intent: ChangeIntent;
}

export interface DeleteManyIborIndexConventionFixingCalendarsResponse {
    result: Result;
}

export interface ListIborIndexConventionFixingCalendarVersionsRequest {
    key: IborIndexConventionFixingCalendarKey;
    offset: number;
    limit: number;
    order: Order;
    filter: IborIndexConventionFixingCalendarVersionsFilter | null;
}

export interface ListIborIndexConventionFixingCalendarVersionsResponse {
    result: Result;
    versions: IborIndexConventionFixingCalendar[];
    total: number;
}

export interface GetIborIndexConventionFixingCalendarVersionRequest {
    key: IborIndexConventionFixingCalendarVersionKey;
}

export interface GetIborIndexConventionFixingCalendarVersionResponse {
    result: Result;
    version: IborIndexConventionFixingCalendar | null;
}

export const subjects = {
    list_ibor_index_convention_fixing_calendars_request:
        'refdata.v1.ibor_index_convention_fixing_calendars.list',
    get_ibor_index_convention_fixing_calendar_request:
        'refdata.v1.ibor_index_convention_fixing_calendars.get',
    get_many_ibor_index_convention_fixing_calendars_request:
        'refdata.v1.ibor_index_convention_fixing_calendars.get_many',
    put_ibor_index_convention_fixing_calendar_request:
        'refdata.v1.ibor_index_convention_fixing_calendars.put',
    put_many_ibor_index_convention_fixing_calendars_request:
        'refdata.v1.ibor_index_convention_fixing_calendars.put_many',
    delete_ibor_index_convention_fixing_calendar_request:
        'refdata.v1.ibor_index_convention_fixing_calendars.delete',
    delete_many_ibor_index_convention_fixing_calendars_request:
        'refdata.v1.ibor_index_convention_fixing_calendars.delete_many',
    list_ibor_index_convention_fixing_calendar_versions_request:
        'refdata.v1.ibor_index_convention_fixing_calendars_versions.list',
    get_ibor_index_convention_fixing_calendar_version_request:
        'refdata.v1.ibor_index_convention_fixing_calendars_versions.get',
} as const;
/**
 * Whether a message needs an established session first. An operation that
 * produces the session cannot present one, so a client reads this rather than
 * assuming every call carries a token.
 */
export const requiresSession = {
    list_ibor_index_convention_fixing_calendars_request: true,
    get_ibor_index_convention_fixing_calendar_request: true,
    get_many_ibor_index_convention_fixing_calendars_request: true,
    put_ibor_index_convention_fixing_calendar_request: true,
    put_many_ibor_index_convention_fixing_calendars_request: true,
    delete_ibor_index_convention_fixing_calendar_request: true,
    delete_many_ibor_index_convention_fixing_calendars_request: true,
    list_ibor_index_convention_fixing_calendar_versions_request: true,
    get_ibor_index_convention_fixing_calendar_version_request: true,
} as const;

/**
 * The subjects this resource's changes are announced on. One payload is
 * addressed by three subjects, because the last segment is the action the
 * payload reports.
 */
export const eventSubjects = {
    created: 'refdata.v1.events.ibor_index_convention_fixing_calendars.created',
    updated: 'refdata.v1.events.ibor_index_convention_fixing_calendars.updated',
    deleted: 'refdata.v1.events.ibor_index_convention_fixing_calendars.deleted',
} as const;
