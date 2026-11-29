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
import type { IrVolSurfacePublish } from '../domain/ir_vol_surface_publish.js';
import type { Order } from '../../../utility/protocol.js';
import type { Result } from '../../../utility/protocol.js';
import type { Scope } from '../../../utility/protocol.js';

export interface IrVolSurfacePublishKey {
    id: string;
}

export interface IrVolSurfacePublishLookup {
    key: IrVolSurfacePublishKey;
    ir_vol_surface_publish: IrVolSurfacePublish | null;
}

export interface IrVolSurfacePublishesFilter {
    request_id: string | null;
    blueprint_id: string | null;
    party_id: string | null;
    publication_id: string | null;
    id_one_of: string[] | null;
    request_id_one_of: string[] | null;
    blueprint_id_one_of: string[] | null;
    party_id_one_of: string[] | null;
    publication_id_one_of: string[] | null;
}

export interface IrVolSurfacePublishEvent {
    event_id: string;
    key: IrVolSurfacePublishKey;
    action: string;
    version: number;
    occurred_at: string;
    correlation_id: string | null;
}

export interface IrVolSurfacePublishVersionKey {
    ir_vol_surface_publish: IrVolSurfacePublishKey;
    version: number;
}

export interface IrVolSurfacePublishVersionsFilter {
    version: number | null;
    from_version: number | null;
    to_version: number | null;
}

export interface ListIrVolSurfacePublishesRequest {
    offset: number;
    limit: number;
    order: Order;
    filter: IrVolSurfacePublishesFilter | null;
    as_of: string | null;
}

export interface ListIrVolSurfacePublishesResponse {
    result: Result;
    publishes: IrVolSurfacePublish[];
    total: number;
}

export interface GetIrVolSurfacePublishRequest {
    key: IrVolSurfacePublishKey;
}

export interface GetIrVolSurfacePublishResponse {
    result: Result;
    ir_vol_surface_publish: IrVolSurfacePublish | null;
}

export interface GetManyIrVolSurfacePublishesRequest {
    keys: IrVolSurfacePublishKey[];
}

export interface GetManyIrVolSurfacePublishesResponse {
    result: Result;
    entries: IrVolSurfacePublishLookup[];
}

export interface ListByRequestIdIrVolSurfacePublishesRequest {
    request_id: string;
    scope: Scope;
    offset: number;
    limit: number;
    order: Order;
    filter: IrVolSurfacePublishesFilter | null;
}

export interface ListByRequestIdIrVolSurfacePublishesResponse {
    result: Result;
    publishes: IrVolSurfacePublish[];
    total: number;
}

export interface ListIrVolSurfacePublishVersionsRequest {
    key: IrVolSurfacePublishKey;
    offset: number;
    limit: number;
    order: Order;
    filter: IrVolSurfacePublishVersionsFilter | null;
}

export interface ListIrVolSurfacePublishVersionsResponse {
    result: Result;
    versions: IrVolSurfacePublish[];
    total: number;
}

export interface GetIrVolSurfacePublishVersionRequest {
    key: IrVolSurfacePublishVersionKey;
}

export interface GetIrVolSurfacePublishVersionResponse {
    result: Result;
    version: IrVolSurfacePublish | null;
}

export const subjects = {
    list_ir_vol_surface_publishes_request: 'marketdata.v1.ir_vol_surface_publishes.list',
    get_ir_vol_surface_publish_request: 'marketdata.v1.ir_vol_surface_publishes.get',
    get_many_ir_vol_surface_publishes_request: 'marketdata.v1.ir_vol_surface_publishes.get_many',
    list_by_request_id_ir_vol_surface_publishes_request:
        'marketdata.v1.ir_vol_surface_publishes.list_by_request_id',
    list_ir_vol_surface_publish_versions_request:
        'marketdata.v1.ir_vol_surface_publishes_versions.list',
    get_ir_vol_surface_publish_version_request:
        'marketdata.v1.ir_vol_surface_publishes_versions.get',
} as const;
/**
 * Whether a message needs an established session first. An operation that
 * produces the session cannot present one, so a client reads this rather than
 * assuming every call carries a token.
 */
export const requiresSession = {
    list_ir_vol_surface_publishes_request: true,
    get_ir_vol_surface_publish_request: true,
    get_many_ir_vol_surface_publishes_request: true,
    list_by_request_id_ir_vol_surface_publishes_request: true,
    list_ir_vol_surface_publish_versions_request: true,
    get_ir_vol_surface_publish_version_request: true,
} as const;

/**
 * The subjects this resource's changes are announced on. One payload is
 * addressed by three subjects, because the last segment is the action the
 * payload reports.
 */
export const eventSubjects = {
    created: 'marketdata.v1.events.ir_vol_surface_publishes.created',
    updated: 'marketdata.v1.events.ir_vol_surface_publishes.updated',
    deleted: 'marketdata.v1.events.ir_vol_surface_publishes.deleted',
} as const;
