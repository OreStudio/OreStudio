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
import type { ValuationRoute } from '../domain/valuation_route.js';
import type { ChangeIntent } from '../../../utility/protocol.js';
import type { Order } from '../../../utility/protocol.js';
import type { Precondition } from '../../../utility/protocol.js';
import type { Result } from '../../../utility/protocol.js';

export interface ValuationRouteKey {
    code: string;
}

export interface ValuationRouteWrite {
    code: string;
    name: string;
    description: string;
    display_order: number;
}

export interface ValuationRouteChange {
    write: ValuationRouteWrite;
    precondition: Precondition;
}

export interface ValuationRouteRemoval {
    key: ValuationRouteKey;
    precondition: Precondition;
}

export interface ValuationRouteLookup {
    key: ValuationRouteKey;
    valuation_route: ValuationRoute | null;
}

export interface ValuationRoutesFilter {
    code_one_of: string[] | null;
}

export interface ValuationRouteEvent {
    event_id: string;
    key: ValuationRouteKey;
    action: string;
    version: number;
    occurred_at: string;
    correlation_id: string | null;
}

export interface ValuationRouteVersionKey {
    valuation_route: ValuationRouteKey;
    version: number;
}

export interface ValuationRouteVersionsFilter {
    version: number | null;
    from_version: number | null;
    to_version: number | null;
}

export interface ListValuationRoutesRequest {
    offset: number;
    limit: number;
    order: Order;
    filter: ValuationRoutesFilter | null;
    as_of: string | null;
}

export interface ListValuationRoutesResponse {
    result: Result;
    types: ValuationRoute[];
    total: number;
}

export interface GetValuationRouteRequest {
    key: ValuationRouteKey;
}

export interface GetValuationRouteResponse {
    result: Result;
    valuation_route: ValuationRoute | null;
}

export interface GetManyValuationRoutesRequest {
    keys: ValuationRouteKey[];
}

export interface GetManyValuationRoutesResponse {
    result: Result;
    entries: ValuationRouteLookup[];
}

export interface PutValuationRouteRequest {
    change: ValuationRouteChange;
    intent: ChangeIntent;
}

export interface PutValuationRouteResponse {
    result: Result;
    valuation_route: ValuationRoute | null;
}

export interface PutManyValuationRoutesRequest {
    changes: ValuationRouteChange[];
    intent: ChangeIntent;
}

export interface PutManyValuationRoutesResponse {
    result: Result;
    types: ValuationRoute[];
}

export interface DeleteValuationRouteRequest {
    removal: ValuationRouteRemoval;
    intent: ChangeIntent;
}

export interface DeleteValuationRouteResponse {
    result: Result;
}

export interface DeleteManyValuationRoutesRequest {
    removals: ValuationRouteRemoval[];
    intent: ChangeIntent;
}

export interface DeleteManyValuationRoutesResponse {
    result: Result;
}

export interface ListValuationRouteVersionsRequest {
    key: ValuationRouteKey;
    offset: number;
    limit: number;
    order: Order;
    filter: ValuationRouteVersionsFilter | null;
}

export interface ListValuationRouteVersionsResponse {
    result: Result;
    versions: ValuationRoute[];
    total: number;
}

export interface GetValuationRouteVersionRequest {
    key: ValuationRouteVersionKey;
}

export interface GetValuationRouteVersionResponse {
    result: Result;
    version: ValuationRoute | null;
}

export const subjects = {
    list_valuation_routes_request: 'refdata.v1.valuation_routes.list',
    get_valuation_route_request: 'refdata.v1.valuation_routes.get',
    get_many_valuation_routes_request: 'refdata.v1.valuation_routes.get_many',
    put_valuation_route_request: 'refdata.v1.valuation_routes.put',
    put_many_valuation_routes_request: 'refdata.v1.valuation_routes.put_many',
    delete_valuation_route_request: 'refdata.v1.valuation_routes.delete',
    delete_many_valuation_routes_request: 'refdata.v1.valuation_routes.delete_many',
    list_valuation_route_versions_request: 'refdata.v1.valuation_routes_versions.list',
    get_valuation_route_version_request: 'refdata.v1.valuation_routes_versions.get',
} as const;
/**
 * Whether a message needs an established session first. An operation that
 * produces the session cannot present one, so a client reads this rather than
 * assuming every call carries a token.
 */
export const requiresSession = {
    list_valuation_routes_request: true,
    get_valuation_route_request: true,
    get_many_valuation_routes_request: true,
    put_valuation_route_request: true,
    put_many_valuation_routes_request: true,
    delete_valuation_route_request: true,
    delete_many_valuation_routes_request: true,
    list_valuation_route_versions_request: true,
    get_valuation_route_version_request: true,
} as const;

/**
 * The subjects this resource's changes are announced on. One payload is
 * addressed by three subjects, because the last segment is the action the
 * payload reports.
 */
export const eventSubjects = {
    created: 'refdata.v1.events.valuation_routes.created',
    updated: 'refdata.v1.events.valuation_routes.updated',
    deleted: 'refdata.v1.events.valuation_routes.deleted',
} as const;
