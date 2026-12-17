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
import type { CrossCurrencyBasisCalendar } from '../domain/cross_currency_basis_calendar.js';
import type { ChangeIntent } from '../../../utility/protocol.js';
import type { Order } from '../../../utility/protocol.js';
import type { Precondition } from '../../../utility/protocol.js';
import type { Result } from '../../../utility/protocol.js';
import type { Scope } from '../../../utility/protocol.js';

export interface CrossCurrencyBasisCalendarKey {
    id: string;
}

export interface CrossCurrencyBasisCalendarWrite {
    id: string;
    convention_id: string;
    calendar_code: string;
}

export interface CrossCurrencyBasisCalendarChange {
    write: CrossCurrencyBasisCalendarWrite;
    precondition: Precondition;
}

export interface CrossCurrencyBasisCalendarRemoval {
    key: CrossCurrencyBasisCalendarKey;
    precondition: Precondition;
}

export interface CrossCurrencyBasisCalendarLookup {
    key: CrossCurrencyBasisCalendarKey;
    cross_currency_basis_calendar: CrossCurrencyBasisCalendar | null;
}

export interface CrossCurrencyBasisCalendarsFilter {
    convention_id: string | null;
    id_one_of: string[] | null;
    convention_id_one_of: string[] | null;
}

export interface CrossCurrencyBasisCalendarEvent {
    event_id: string;
    key: CrossCurrencyBasisCalendarKey;
    action: string;
    version: number;
    occurred_at: string;
    correlation_id: string | null;
}

export interface CrossCurrencyBasisCalendarVersionKey {
    cross_currency_basis_calendar: CrossCurrencyBasisCalendarKey;
    version: number;
}

export interface CrossCurrencyBasisCalendarVersionsFilter {
    version: number | null;
    from_version: number | null;
    to_version: number | null;
}

export interface ListCrossCurrencyBasisCalendarsRequest {
    offset: number;
    limit: number;
    order: Order;
    filter: CrossCurrencyBasisCalendarsFilter | null;
    as_of: string | null;
}

export interface ListCrossCurrencyBasisCalendarsResponse {
    result: Result;
    cross_currency_basis_calendars: CrossCurrencyBasisCalendar[];
    total: number;
}

export interface GetCrossCurrencyBasisCalendarRequest {
    key: CrossCurrencyBasisCalendarKey;
}

export interface GetCrossCurrencyBasisCalendarResponse {
    result: Result;
    cross_currency_basis_calendar: CrossCurrencyBasisCalendar | null;
}

export interface GetManyCrossCurrencyBasisCalendarsRequest {
    keys: CrossCurrencyBasisCalendarKey[];
}

export interface GetManyCrossCurrencyBasisCalendarsResponse {
    result: Result;
    entries: CrossCurrencyBasisCalendarLookup[];
}

export interface PutCrossCurrencyBasisCalendarRequest {
    change: CrossCurrencyBasisCalendarChange;
    intent: ChangeIntent;
}

export interface PutCrossCurrencyBasisCalendarResponse {
    result: Result;
    cross_currency_basis_calendar: CrossCurrencyBasisCalendar | null;
}

export interface PutManyCrossCurrencyBasisCalendarsRequest {
    changes: CrossCurrencyBasisCalendarChange[];
    intent: ChangeIntent;
}

export interface PutManyCrossCurrencyBasisCalendarsResponse {
    result: Result;
    cross_currency_basis_calendars: CrossCurrencyBasisCalendar[];
}

export interface DeleteCrossCurrencyBasisCalendarRequest {
    removal: CrossCurrencyBasisCalendarRemoval;
    intent: ChangeIntent;
}

export interface DeleteCrossCurrencyBasisCalendarResponse {
    result: Result;
}

export interface DeleteManyCrossCurrencyBasisCalendarsRequest {
    removals: CrossCurrencyBasisCalendarRemoval[];
    intent: ChangeIntent;
}

export interface DeleteManyCrossCurrencyBasisCalendarsResponse {
    result: Result;
}

export interface ListByConventionIdCrossCurrencyBasisCalendarsRequest {
    convention_id: string;
    scope: Scope;
    offset: number;
    limit: number;
    order: Order;
    filter: CrossCurrencyBasisCalendarsFilter | null;
}

export interface ListByConventionIdCrossCurrencyBasisCalendarsResponse {
    result: Result;
    cross_currency_basis_calendars: CrossCurrencyBasisCalendar[];
    total: number;
}

export interface ListCrossCurrencyBasisCalendarVersionsRequest {
    key: CrossCurrencyBasisCalendarKey;
    offset: number;
    limit: number;
    order: Order;
    filter: CrossCurrencyBasisCalendarVersionsFilter | null;
}

export interface ListCrossCurrencyBasisCalendarVersionsResponse {
    result: Result;
    versions: CrossCurrencyBasisCalendar[];
    total: number;
}

export interface GetCrossCurrencyBasisCalendarVersionRequest {
    key: CrossCurrencyBasisCalendarVersionKey;
}

export interface GetCrossCurrencyBasisCalendarVersionResponse {
    result: Result;
    version: CrossCurrencyBasisCalendar | null;
}

export const subjects = {
    list_cross_currency_basis_calendars_request: 'refdata.v1.cross_currency_basis_calendars.list',
    get_cross_currency_basis_calendar_request: 'refdata.v1.cross_currency_basis_calendars.get',
    get_many_cross_currency_basis_calendars_request:
        'refdata.v1.cross_currency_basis_calendars.get_many',
    put_cross_currency_basis_calendar_request: 'refdata.v1.cross_currency_basis_calendars.put',
    put_many_cross_currency_basis_calendars_request:
        'refdata.v1.cross_currency_basis_calendars.put_many',
    delete_cross_currency_basis_calendar_request:
        'refdata.v1.cross_currency_basis_calendars.delete',
    delete_many_cross_currency_basis_calendars_request:
        'refdata.v1.cross_currency_basis_calendars.delete_many',
    list_by_convention_id_cross_currency_basis_calendars_request:
        'refdata.v1.cross_currency_basis_calendars.list_by_convention_id',
    list_cross_currency_basis_calendar_versions_request:
        'refdata.v1.cross_currency_basis_calendars_versions.list',
    get_cross_currency_basis_calendar_version_request:
        'refdata.v1.cross_currency_basis_calendars_versions.get',
} as const;
/**
 * Whether a message needs an established session first. An operation that
 * produces the session cannot present one, so a client reads this rather than
 * assuming every call carries a token.
 */
export const requiresSession = {
    list_cross_currency_basis_calendars_request: true,
    get_cross_currency_basis_calendar_request: true,
    get_many_cross_currency_basis_calendars_request: true,
    put_cross_currency_basis_calendar_request: true,
    put_many_cross_currency_basis_calendars_request: true,
    delete_cross_currency_basis_calendar_request: true,
    delete_many_cross_currency_basis_calendars_request: true,
    list_by_convention_id_cross_currency_basis_calendars_request: true,
    list_cross_currency_basis_calendar_versions_request: true,
    get_cross_currency_basis_calendar_version_request: true,
} as const;

/**
 * The subjects this resource's changes are announced on. One payload is
 * addressed by three subjects, because the last segment is the action the
 * payload reports.
 */
export const eventSubjects = {
    created: 'refdata.v1.events.cross_currency_basis_calendars.created',
    updated: 'refdata.v1.events.cross_currency_basis_calendars.updated',
    deleted: 'refdata.v1.events.cross_currency_basis_calendars.deleted',
} as const;
