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
import type { CapFloorVolView } from '../domain/cap_floor_vol_view.js';
import type { ChangeIntent } from '../../../utility/protocol.js';
import type { Order } from '../../../utility/protocol.js';
import type { Precondition } from '../../../utility/protocol.js';
import type { Result } from '../../../utility/protocol.js';

export interface CapFloorVolViewKey {
    id: string;
}

export interface CapFloorVolViewWrite {
    id: string;
    feed_id: string;
    contributor_id: string;
    config_id: string;
    folder_id: string | null;
    source_name: string;
    enabled: boolean;
    auto_start: boolean;
}

export interface CapFloorVolViewChange {
    write: CapFloorVolViewWrite;
    precondition: Precondition;
}

export interface CapFloorVolViewRemoval {
    key: CapFloorVolViewKey;
    precondition: Precondition;
}

export interface CapFloorVolViewLookup {
    key: CapFloorVolViewKey;
    cap_floor_vol_view: CapFloorVolView | null;
}

export interface CapFloorVolViewsFilter {
    feed_id: string | null;
    contributor_id: string | null;
    id_one_of: string[] | null;
    feed_id_one_of: string[] | null;
    contributor_id_one_of: string[] | null;
}

export interface CapFloorVolViewEvent {
    event_id: string;
    key: CapFloorVolViewKey;
    action: string;
    version: number;
    occurred_at: string;
    correlation_id: string | null;
}

export interface CapFloorVolViewVersionKey {
    cap_floor_vol_view: CapFloorVolViewKey;
    version: number;
}

export interface CapFloorVolViewVersionsFilter {
    version: number | null;
    from_version: number | null;
    to_version: number | null;
}

export interface ListCapFloorVolViewsRequest {
    offset: number;
    limit: number;
    order: Order;
    filter: CapFloorVolViewsFilter | null;
    as_of: string | null;
}

export interface ListCapFloorVolViewsResponse {
    result: Result;
    cap_floor_vol_views: CapFloorVolView[];
    total: number;
}

export interface GetCapFloorVolViewRequest {
    key: CapFloorVolViewKey;
}

export interface GetCapFloorVolViewResponse {
    result: Result;
    cap_floor_vol_view: CapFloorVolView | null;
}

export interface GetManyCapFloorVolViewsRequest {
    keys: CapFloorVolViewKey[];
}

export interface GetManyCapFloorVolViewsResponse {
    result: Result;
    entries: CapFloorVolViewLookup[];
}

export interface PutCapFloorVolViewRequest {
    change: CapFloorVolViewChange;
    intent: ChangeIntent;
}

export interface PutCapFloorVolViewResponse {
    result: Result;
    cap_floor_vol_view: CapFloorVolView | null;
}

export interface PutManyCapFloorVolViewsRequest {
    changes: CapFloorVolViewChange[];
    intent: ChangeIntent;
}

export interface PutManyCapFloorVolViewsResponse {
    result: Result;
    cap_floor_vol_views: CapFloorVolView[];
}

export interface DeleteCapFloorVolViewRequest {
    removal: CapFloorVolViewRemoval;
    intent: ChangeIntent;
}

export interface DeleteCapFloorVolViewResponse {
    result: Result;
}

export interface DeleteManyCapFloorVolViewsRequest {
    removals: CapFloorVolViewRemoval[];
    intent: ChangeIntent;
}

export interface DeleteManyCapFloorVolViewsResponse {
    result: Result;
}

export interface ListCapFloorVolViewVersionsRequest {
    key: CapFloorVolViewKey;
    offset: number;
    limit: number;
    order: Order;
    filter: CapFloorVolViewVersionsFilter | null;
}

export interface ListCapFloorVolViewVersionsResponse {
    result: Result;
    versions: CapFloorVolView[];
    total: number;
}

export interface GetCapFloorVolViewVersionRequest {
    key: CapFloorVolViewVersionKey;
}

export interface GetCapFloorVolViewVersionResponse {
    result: Result;
    version: CapFloorVolView | null;
}

export const subjects = {
    list_cap_floor_vol_views_request: 'synthetic.v1.cap_floor_vol_views.list',
    get_cap_floor_vol_view_request: 'synthetic.v1.cap_floor_vol_views.get',
    get_many_cap_floor_vol_views_request: 'synthetic.v1.cap_floor_vol_views.get_many',
    put_cap_floor_vol_view_request: 'synthetic.v1.cap_floor_vol_views.put',
    put_many_cap_floor_vol_views_request: 'synthetic.v1.cap_floor_vol_views.put_many',
    delete_cap_floor_vol_view_request: 'synthetic.v1.cap_floor_vol_views.delete',
    delete_many_cap_floor_vol_views_request: 'synthetic.v1.cap_floor_vol_views.delete_many',
    list_cap_floor_vol_view_versions_request: 'synthetic.v1.cap_floor_vol_views_versions.list',
    get_cap_floor_vol_view_version_request: 'synthetic.v1.cap_floor_vol_views_versions.get',
} as const;
/**
 * Whether a message needs an established session first. An operation that
 * produces the session cannot present one, so a client reads this rather than
 * assuming every call carries a token.
 */
export const requiresSession = {
    list_cap_floor_vol_views_request: true,
    get_cap_floor_vol_view_request: true,
    get_many_cap_floor_vol_views_request: true,
    put_cap_floor_vol_view_request: true,
    put_many_cap_floor_vol_views_request: true,
    delete_cap_floor_vol_view_request: true,
    delete_many_cap_floor_vol_views_request: true,
    list_cap_floor_vol_view_versions_request: true,
    get_cap_floor_vol_view_version_request: true,
} as const;

/**
 * The subjects this resource's changes are announced on. One payload is
 * addressed by three subjects, because the last segment is the action the
 * payload reports.
 */
export const eventSubjects = {
    created: 'synthetic.v1.events.cap_floor_vol_views.created',
    updated: 'synthetic.v1.events.cap_floor_vol_views.updated',
    deleted: 'synthetic.v1.events.cap_floor_vol_views.deleted',
} as const;
