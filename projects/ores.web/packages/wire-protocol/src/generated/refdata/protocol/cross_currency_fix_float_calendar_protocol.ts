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
import type { CrossCurrencyFixFloatCalendar } from '../domain/cross_currency_fix_float_calendar.js';
import type { ChangeIntent } from '../../../utility/protocol.js';
import type { Order } from '../../../utility/protocol.js';
import type { Precondition } from '../../../utility/protocol.js';
import type { Result } from '../../../utility/protocol.js';
import type { Scope } from '../../../utility/protocol.js';

export interface CrossCurrencyFixFloatCalendarKey {
    id: string;
}

export interface CrossCurrencyFixFloatCalendarWrite {
    id: string;
    convention_id: string;
    calendar_code: string;
}

export interface CrossCurrencyFixFloatCalendarChange {
    write: CrossCurrencyFixFloatCalendarWrite;
    precondition: Precondition;
}

export interface CrossCurrencyFixFloatCalendarRemoval {
    key: CrossCurrencyFixFloatCalendarKey;
    precondition: Precondition;
}

export interface CrossCurrencyFixFloatCalendarLookup {
    key: CrossCurrencyFixFloatCalendarKey;
    cross_currency_fix_float_calendar: CrossCurrencyFixFloatCalendar | null;
}

export interface CrossCurrencyFixFloatCalendarsFilter {
    convention_id: string | null;
    id_one_of: string[] | null;
    convention_id_one_of: string[] | null;
}

export interface CrossCurrencyFixFloatCalendarEvent {
    event_id: string;
    key: CrossCurrencyFixFloatCalendarKey;
    action: string;
    version: number;
    occurred_at: string;
    correlation_id: string | null;
}

export interface CrossCurrencyFixFloatCalendarVersionKey {
    cross_currency_fix_float_calendar: CrossCurrencyFixFloatCalendarKey;
    version: number;
}

export interface CrossCurrencyFixFloatCalendarVersionsFilter {
    version: number | null;
    from_version: number | null;
    to_version: number | null;
}

export interface ListCrossCurrencyFixFloatCalendarsRequest {
    offset: number;
    limit: number;
    order: Order;
    filter: CrossCurrencyFixFloatCalendarsFilter | null;
    as_of: string | null;
}

export interface ListCrossCurrencyFixFloatCalendarsResponse {
    result: Result;
    cross_currency_fix_float_calendars: CrossCurrencyFixFloatCalendar[];
    total: number;
}

export interface GetCrossCurrencyFixFloatCalendarRequest {
    key: CrossCurrencyFixFloatCalendarKey;
}

export interface GetCrossCurrencyFixFloatCalendarResponse {
    result: Result;
    cross_currency_fix_float_calendar: CrossCurrencyFixFloatCalendar | null;
}

export interface GetManyCrossCurrencyFixFloatCalendarsRequest {
    keys: CrossCurrencyFixFloatCalendarKey[];
}

export interface GetManyCrossCurrencyFixFloatCalendarsResponse {
    result: Result;
    entries: CrossCurrencyFixFloatCalendarLookup[];
}

export interface PutCrossCurrencyFixFloatCalendarRequest {
    change: CrossCurrencyFixFloatCalendarChange;
    intent: ChangeIntent;
}

export interface PutCrossCurrencyFixFloatCalendarResponse {
    result: Result;
    cross_currency_fix_float_calendar: CrossCurrencyFixFloatCalendar | null;
}

export interface PutManyCrossCurrencyFixFloatCalendarsRequest {
    changes: CrossCurrencyFixFloatCalendarChange[];
    intent: ChangeIntent;
}

export interface PutManyCrossCurrencyFixFloatCalendarsResponse {
    result: Result;
    cross_currency_fix_float_calendars: CrossCurrencyFixFloatCalendar[];
}

export interface DeleteCrossCurrencyFixFloatCalendarRequest {
    removal: CrossCurrencyFixFloatCalendarRemoval;
    intent: ChangeIntent;
}

export interface DeleteCrossCurrencyFixFloatCalendarResponse {
    result: Result;
}

export interface DeleteManyCrossCurrencyFixFloatCalendarsRequest {
    removals: CrossCurrencyFixFloatCalendarRemoval[];
    intent: ChangeIntent;
}

export interface DeleteManyCrossCurrencyFixFloatCalendarsResponse {
    result: Result;
}

export interface ListByConventionIdCrossCurrencyFixFloatCalendarsRequest {
    convention_id: string;
    scope: Scope;
    offset: number;
    limit: number;
    order: Order;
    filter: CrossCurrencyFixFloatCalendarsFilter | null;
}

export interface ListByConventionIdCrossCurrencyFixFloatCalendarsResponse {
    result: Result;
    cross_currency_fix_float_calendars: CrossCurrencyFixFloatCalendar[];
    total: number;
}

export interface ListCrossCurrencyFixFloatCalendarVersionsRequest {
    key: CrossCurrencyFixFloatCalendarKey;
    offset: number;
    limit: number;
    order: Order;
    filter: CrossCurrencyFixFloatCalendarVersionsFilter | null;
}

export interface ListCrossCurrencyFixFloatCalendarVersionsResponse {
    result: Result;
    versions: CrossCurrencyFixFloatCalendar[];
    total: number;
}

export interface GetCrossCurrencyFixFloatCalendarVersionRequest {
    key: CrossCurrencyFixFloatCalendarVersionKey;
}

export interface GetCrossCurrencyFixFloatCalendarVersionResponse {
    result: Result;
    version: CrossCurrencyFixFloatCalendar | null;
}

export const subjects = {
    list_cross_currency_fix_float_calendars_request:
        'refdata.v1.cross_currency_fix_float_calendars.list',
    get_cross_currency_fix_float_calendar_request:
        'refdata.v1.cross_currency_fix_float_calendars.get',
    get_many_cross_currency_fix_float_calendars_request:
        'refdata.v1.cross_currency_fix_float_calendars.get_many',
    put_cross_currency_fix_float_calendar_request:
        'refdata.v1.cross_currency_fix_float_calendars.put',
    put_many_cross_currency_fix_float_calendars_request:
        'refdata.v1.cross_currency_fix_float_calendars.put_many',
    delete_cross_currency_fix_float_calendar_request:
        'refdata.v1.cross_currency_fix_float_calendars.delete',
    delete_many_cross_currency_fix_float_calendars_request:
        'refdata.v1.cross_currency_fix_float_calendars.delete_many',
    list_by_convention_id_cross_currency_fix_float_calendars_request:
        'refdata.v1.cross_currency_fix_float_calendars.list_by_convention_id',
    list_cross_currency_fix_float_calendar_versions_request:
        'refdata.v1.cross_currency_fix_float_calendars_versions.list',
    get_cross_currency_fix_float_calendar_version_request:
        'refdata.v1.cross_currency_fix_float_calendars_versions.get',
} as const;
/**
 * Whether a message needs an established session first. An operation that
 * produces the session cannot present one, so a client reads this rather than
 * assuming every call carries a token.
 */
export const requiresSession = {
    list_cross_currency_fix_float_calendars_request: true,
    get_cross_currency_fix_float_calendar_request: true,
    get_many_cross_currency_fix_float_calendars_request: true,
    put_cross_currency_fix_float_calendar_request: true,
    put_many_cross_currency_fix_float_calendars_request: true,
    delete_cross_currency_fix_float_calendar_request: true,
    delete_many_cross_currency_fix_float_calendars_request: true,
    list_by_convention_id_cross_currency_fix_float_calendars_request: true,
    list_cross_currency_fix_float_calendar_versions_request: true,
    get_cross_currency_fix_float_calendar_version_request: true,
} as const;

/**
 * The subjects this resource's changes are announced on. One payload is
 * addressed by three subjects, because the last segment is the action the
 * payload reports.
 */
export const eventSubjects = {
    created: 'refdata.v1.events.cross_currency_fix_float_calendars.created',
    updated: 'refdata.v1.events.cross_currency_fix_float_calendars.updated',
    deleted: 'refdata.v1.events.cross_currency_fix_float_calendars.deleted',
} as const;
