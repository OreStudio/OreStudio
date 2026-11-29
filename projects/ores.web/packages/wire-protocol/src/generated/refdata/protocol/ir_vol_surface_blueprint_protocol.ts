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
import type { IrVolSurfaceBlueprint } from '../domain/ir_vol_surface_blueprint.js';
import type { ChangeIntent } from '../../../utility/protocol.js';
import type { Order } from '../../../utility/protocol.js';
import type { Precondition } from '../../../utility/protocol.js';
import type { Result } from '../../../utility/protocol.js';

export interface IrVolSurfaceBlueprintKey {
    id: string;
}

export interface IrVolSurfaceBlueprintWrite {
    id: string;
    output_series_id: string;
    name: string;
    currency_code: string;
    volatility_type: string;
    shift: number;
    smile_model: string;
    expiry_interpolation: string;
    source_series_id: string;
    output_expiries: string;
    output_terms: string;
    output_strike_levels: string;
}

export interface IrVolSurfaceBlueprintChange {
    write: IrVolSurfaceBlueprintWrite;
    precondition: Precondition;
}

export interface IrVolSurfaceBlueprintRemoval {
    key: IrVolSurfaceBlueprintKey;
    precondition: Precondition;
}

export interface IrVolSurfaceBlueprintLookup {
    key: IrVolSurfaceBlueprintKey;
    ir_vol_surface_blueprint: IrVolSurfaceBlueprint | null;
}

export interface IrVolSurfaceBlueprintsFilter {
    currency_code: string | null;
    id_one_of: string[] | null;
    currency_code_one_of: string[] | null;
    search: string | null;
}

export interface IrVolSurfaceBlueprintEvent {
    event_id: string;
    key: IrVolSurfaceBlueprintKey;
    action: string;
    version: number;
    occurred_at: string;
    correlation_id: string | null;
}

export interface IrVolSurfaceBlueprintVersionKey {
    ir_vol_surface_blueprint: IrVolSurfaceBlueprintKey;
    version: number;
}

export interface IrVolSurfaceBlueprintVersionsFilter {
    version: number | null;
    from_version: number | null;
    to_version: number | null;
}

export interface ListIrVolSurfaceBlueprintsRequest {
    offset: number;
    limit: number;
    order: Order;
    filter: IrVolSurfaceBlueprintsFilter | null;
    as_of: string | null;
}

export interface ListIrVolSurfaceBlueprintsResponse {
    result: Result;
    blueprints: IrVolSurfaceBlueprint[];
    total: number;
}

export interface GetIrVolSurfaceBlueprintRequest {
    key: IrVolSurfaceBlueprintKey;
}

export interface GetIrVolSurfaceBlueprintResponse {
    result: Result;
    ir_vol_surface_blueprint: IrVolSurfaceBlueprint | null;
}

export interface GetManyIrVolSurfaceBlueprintsRequest {
    keys: IrVolSurfaceBlueprintKey[];
}

export interface GetManyIrVolSurfaceBlueprintsResponse {
    result: Result;
    entries: IrVolSurfaceBlueprintLookup[];
}

export interface PutIrVolSurfaceBlueprintRequest {
    change: IrVolSurfaceBlueprintChange;
    intent: ChangeIntent;
}

export interface PutIrVolSurfaceBlueprintResponse {
    result: Result;
    ir_vol_surface_blueprint: IrVolSurfaceBlueprint | null;
}

export interface PutManyIrVolSurfaceBlueprintsRequest {
    changes: IrVolSurfaceBlueprintChange[];
    intent: ChangeIntent;
}

export interface PutManyIrVolSurfaceBlueprintsResponse {
    result: Result;
    blueprints: IrVolSurfaceBlueprint[];
}

export interface DeleteIrVolSurfaceBlueprintRequest {
    removal: IrVolSurfaceBlueprintRemoval;
    intent: ChangeIntent;
}

export interface DeleteIrVolSurfaceBlueprintResponse {
    result: Result;
}

export interface DeleteManyIrVolSurfaceBlueprintsRequest {
    removals: IrVolSurfaceBlueprintRemoval[];
    intent: ChangeIntent;
}

export interface DeleteManyIrVolSurfaceBlueprintsResponse {
    result: Result;
}

export interface ListIrVolSurfaceBlueprintVersionsRequest {
    key: IrVolSurfaceBlueprintKey;
    offset: number;
    limit: number;
    order: Order;
    filter: IrVolSurfaceBlueprintVersionsFilter | null;
}

export interface ListIrVolSurfaceBlueprintVersionsResponse {
    result: Result;
    versions: IrVolSurfaceBlueprint[];
    total: number;
}

export interface GetIrVolSurfaceBlueprintVersionRequest {
    key: IrVolSurfaceBlueprintVersionKey;
}

export interface GetIrVolSurfaceBlueprintVersionResponse {
    result: Result;
    version: IrVolSurfaceBlueprint | null;
}

export const subjects = {
    list_ir_vol_surface_blueprints_request: 'refdata.v1.ir_vol_surface_blueprints.list',
    get_ir_vol_surface_blueprint_request: 'refdata.v1.ir_vol_surface_blueprints.get',
    get_many_ir_vol_surface_blueprints_request: 'refdata.v1.ir_vol_surface_blueprints.get_many',
    put_ir_vol_surface_blueprint_request: 'refdata.v1.ir_vol_surface_blueprints.put',
    put_many_ir_vol_surface_blueprints_request: 'refdata.v1.ir_vol_surface_blueprints.put_many',
    delete_ir_vol_surface_blueprint_request: 'refdata.v1.ir_vol_surface_blueprints.delete',
    delete_many_ir_vol_surface_blueprints_request:
        'refdata.v1.ir_vol_surface_blueprints.delete_many',
    list_ir_vol_surface_blueprint_versions_request:
        'refdata.v1.ir_vol_surface_blueprints_versions.list',
    get_ir_vol_surface_blueprint_version_request:
        'refdata.v1.ir_vol_surface_blueprints_versions.get',
} as const;
/**
 * Whether a message needs an established session first. An operation that
 * produces the session cannot present one, so a client reads this rather than
 * assuming every call carries a token.
 */
export const requiresSession = {
    list_ir_vol_surface_blueprints_request: true,
    get_ir_vol_surface_blueprint_request: true,
    get_many_ir_vol_surface_blueprints_request: true,
    put_ir_vol_surface_blueprint_request: true,
    put_many_ir_vol_surface_blueprints_request: true,
    delete_ir_vol_surface_blueprint_request: true,
    delete_many_ir_vol_surface_blueprints_request: true,
    list_ir_vol_surface_blueprint_versions_request: true,
    get_ir_vol_surface_blueprint_version_request: true,
} as const;

/**
 * The subjects this resource's changes are announced on. One payload is
 * addressed by three subjects, because the last segment is the action the
 * payload reports.
 */
export const eventSubjects = {
    created: 'refdata.v1.events.ir_vol_surface_blueprints.created',
    updated: 'refdata.v1.events.ir_vol_surface_blueprints.updated',
    deleted: 'refdata.v1.events.ir_vol_surface_blueprints.deleted',
} as const;
