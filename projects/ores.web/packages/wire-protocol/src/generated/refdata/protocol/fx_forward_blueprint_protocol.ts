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
import type { FxForwardBlueprint } from '../domain/fx_forward_blueprint.js';
import type { ChangeIntent } from '../../../utility/protocol.js';
import type { Order } from '../../../utility/protocol.js';
import type { Precondition } from '../../../utility/protocol.js';
import type { Result } from '../../../utility/protocol.js';

export interface FxForwardBlueprintKey {
    id: string;
}

export interface FxForwardBlueprintWrite {
    id: string;
    party_id: string;
    base_currency_code: string;
    quote_currency_code: string;
    name: string;
    method: string;
}

export interface FxForwardBlueprintChange {
    write: FxForwardBlueprintWrite;
    precondition: Precondition;
}

export interface FxForwardBlueprintRemoval {
    key: FxForwardBlueprintKey;
    precondition: Precondition;
}

export interface FxForwardBlueprintLookup {
    key: FxForwardBlueprintKey;
    fx_forward_blueprint: FxForwardBlueprint | null;
}

export interface FxForwardBlueprintsFilter {
    base_currency_code: string | null;
    quote_currency_code: string | null;
    id_one_of: string[] | null;
    base_currency_code_one_of: string[] | null;
    quote_currency_code_one_of: string[] | null;
    search: string | null;
}

export interface FxForwardBlueprintEvent {
    event_id: string;
    key: FxForwardBlueprintKey;
    action: string;
    version: number;
    occurred_at: string;
    correlation_id: string | null;
}

export interface FxForwardBlueprintVersionKey {
    fx_forward_blueprint: FxForwardBlueprintKey;
    version: number;
}

export interface FxForwardBlueprintVersionsFilter {
    version: number | null;
    from_version: number | null;
    to_version: number | null;
}

export interface ListFxForwardBlueprintsRequest {
    offset: number;
    limit: number;
    order: Order;
    filter: FxForwardBlueprintsFilter | null;
    as_of: string | null;
}

export interface ListFxForwardBlueprintsResponse {
    result: Result;
    blueprints: FxForwardBlueprint[];
    total: number;
}

export interface GetFxForwardBlueprintRequest {
    key: FxForwardBlueprintKey;
}

export interface GetFxForwardBlueprintResponse {
    result: Result;
    fx_forward_blueprint: FxForwardBlueprint | null;
}

export interface GetManyFxForwardBlueprintsRequest {
    keys: FxForwardBlueprintKey[];
}

export interface GetManyFxForwardBlueprintsResponse {
    result: Result;
    entries: FxForwardBlueprintLookup[];
}

export interface PutFxForwardBlueprintRequest {
    change: FxForwardBlueprintChange;
    intent: ChangeIntent;
}

export interface PutFxForwardBlueprintResponse {
    result: Result;
    fx_forward_blueprint: FxForwardBlueprint | null;
}

export interface PutManyFxForwardBlueprintsRequest {
    changes: FxForwardBlueprintChange[];
    intent: ChangeIntent;
}

export interface PutManyFxForwardBlueprintsResponse {
    result: Result;
    blueprints: FxForwardBlueprint[];
}

export interface DeleteFxForwardBlueprintRequest {
    removal: FxForwardBlueprintRemoval;
    intent: ChangeIntent;
}

export interface DeleteFxForwardBlueprintResponse {
    result: Result;
}

export interface DeleteManyFxForwardBlueprintsRequest {
    removals: FxForwardBlueprintRemoval[];
    intent: ChangeIntent;
}

export interface DeleteManyFxForwardBlueprintsResponse {
    result: Result;
}

export interface ListFxForwardBlueprintVersionsRequest {
    key: FxForwardBlueprintKey;
    offset: number;
    limit: number;
    order: Order;
    filter: FxForwardBlueprintVersionsFilter | null;
}

export interface ListFxForwardBlueprintVersionsResponse {
    result: Result;
    versions: FxForwardBlueprint[];
    total: number;
}

export interface GetFxForwardBlueprintVersionRequest {
    key: FxForwardBlueprintVersionKey;
}

export interface GetFxForwardBlueprintVersionResponse {
    result: Result;
    version: FxForwardBlueprint | null;
}

export const subjects = {
    list_fx_forward_blueprints_request: 'refdata.v1.fx_forward_blueprints.list',
    get_fx_forward_blueprint_request: 'refdata.v1.fx_forward_blueprints.get',
    get_many_fx_forward_blueprints_request: 'refdata.v1.fx_forward_blueprints.get_many',
    put_fx_forward_blueprint_request: 'refdata.v1.fx_forward_blueprints.put',
    put_many_fx_forward_blueprints_request: 'refdata.v1.fx_forward_blueprints.put_many',
    delete_fx_forward_blueprint_request: 'refdata.v1.fx_forward_blueprints.delete',
    delete_many_fx_forward_blueprints_request: 'refdata.v1.fx_forward_blueprints.delete_many',
    list_fx_forward_blueprint_versions_request: 'refdata.v1.fx_forward_blueprints_versions.list',
    get_fx_forward_blueprint_version_request: 'refdata.v1.fx_forward_blueprints_versions.get',
} as const;
/**
 * Whether a message needs an established session first. An operation that
 * produces the session cannot present one, so a client reads this rather than
 * assuming every call carries a token.
 */
export const requiresSession = {
    list_fx_forward_blueprints_request: true,
    get_fx_forward_blueprint_request: true,
    get_many_fx_forward_blueprints_request: true,
    put_fx_forward_blueprint_request: true,
    put_many_fx_forward_blueprints_request: true,
    delete_fx_forward_blueprint_request: true,
    delete_many_fx_forward_blueprints_request: true,
    list_fx_forward_blueprint_versions_request: true,
    get_fx_forward_blueprint_version_request: true,
} as const;

/**
 * The subjects this resource's changes are announced on. One payload is
 * addressed by three subjects, because the last segment is the action the
 * payload reports.
 */
export const eventSubjects = {
    created: 'refdata.v1.events.fx_forward_blueprints.created',
    updated: 'refdata.v1.events.fx_forward_blueprints.updated',
    deleted: 'refdata.v1.events.fx_forward_blueprints.deleted',
} as const;
