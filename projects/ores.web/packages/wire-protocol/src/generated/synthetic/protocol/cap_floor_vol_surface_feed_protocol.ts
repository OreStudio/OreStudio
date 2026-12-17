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
import type { CapFloorVolSurfaceFeed } from '../domain/cap_floor_vol_surface_feed.js';
import type { ChangeIntent } from '../../../utility/protocol.js';
import type { Order } from '../../../utility/protocol.js';
import type { Precondition } from '../../../utility/protocol.js';
import type { Result } from '../../../utility/protocol.js';

export interface CapFloorVolSurfaceFeedKey {
    id: string;
}

export interface CapFloorVolSurfaceFeedWrite {
    id: string;
    config_id: string;
    index_name: string;
    currency_code: string;
    source_name: string;
    ticks_per_hour: number;
    enabled: boolean;
    auto_start: boolean;
    folder_id: string | null;
    asset_class_code: string;
    arrival_mode: string;
    branching_ratio: number;
    decay: number;
    sensitivity: number;
    index_tenor: string;
    rate_computation_period: string;
    maturities: string;
    strikes: string;
    curve_name: string;
    index_curve_name: string;
}

export interface CapFloorVolSurfaceFeedChange {
    write: CapFloorVolSurfaceFeedWrite;
    precondition: Precondition;
}

export interface CapFloorVolSurfaceFeedRemoval {
    key: CapFloorVolSurfaceFeedKey;
    precondition: Precondition;
}

export interface CapFloorVolSurfaceFeedLookup {
    key: CapFloorVolSurfaceFeedKey;
    cap_floor_vol_surface_feed: CapFloorVolSurfaceFeed | null;
}

export interface CapFloorVolSurfaceFeedsFilter {
    id_one_of: string[] | null;
}

export interface CapFloorVolSurfaceFeedEvent {
    event_id: string;
    key: CapFloorVolSurfaceFeedKey;
    action: string;
    version: number;
    occurred_at: string;
    correlation_id: string | null;
}

export interface CapFloorVolSurfaceFeedVersionKey {
    cap_floor_vol_surface_feed: CapFloorVolSurfaceFeedKey;
    version: number;
}

export interface CapFloorVolSurfaceFeedVersionsFilter {
    version: number | null;
    from_version: number | null;
    to_version: number | null;
}

export interface ListCapFloorVolSurfaceFeedsRequest {
    offset: number;
    limit: number;
    order: Order;
    filter: CapFloorVolSurfaceFeedsFilter | null;
    as_of: string | null;
}

export interface ListCapFloorVolSurfaceFeedsResponse {
    result: Result;
    cap_floor_vol_surface_feeds: CapFloorVolSurfaceFeed[];
    total: number;
}

export interface GetCapFloorVolSurfaceFeedRequest {
    key: CapFloorVolSurfaceFeedKey;
}

export interface GetCapFloorVolSurfaceFeedResponse {
    result: Result;
    cap_floor_vol_surface_feed: CapFloorVolSurfaceFeed | null;
}

export interface GetManyCapFloorVolSurfaceFeedsRequest {
    keys: CapFloorVolSurfaceFeedKey[];
}

export interface GetManyCapFloorVolSurfaceFeedsResponse {
    result: Result;
    entries: CapFloorVolSurfaceFeedLookup[];
}

export interface PutCapFloorVolSurfaceFeedRequest {
    change: CapFloorVolSurfaceFeedChange;
    intent: ChangeIntent;
}

export interface PutCapFloorVolSurfaceFeedResponse {
    result: Result;
    cap_floor_vol_surface_feed: CapFloorVolSurfaceFeed | null;
}

export interface PutManyCapFloorVolSurfaceFeedsRequest {
    changes: CapFloorVolSurfaceFeedChange[];
    intent: ChangeIntent;
}

export interface PutManyCapFloorVolSurfaceFeedsResponse {
    result: Result;
    cap_floor_vol_surface_feeds: CapFloorVolSurfaceFeed[];
}

export interface DeleteCapFloorVolSurfaceFeedRequest {
    removal: CapFloorVolSurfaceFeedRemoval;
    intent: ChangeIntent;
}

export interface DeleteCapFloorVolSurfaceFeedResponse {
    result: Result;
}

export interface DeleteManyCapFloorVolSurfaceFeedsRequest {
    removals: CapFloorVolSurfaceFeedRemoval[];
    intent: ChangeIntent;
}

export interface DeleteManyCapFloorVolSurfaceFeedsResponse {
    result: Result;
}

export interface ListCapFloorVolSurfaceFeedVersionsRequest {
    key: CapFloorVolSurfaceFeedKey;
    offset: number;
    limit: number;
    order: Order;
    filter: CapFloorVolSurfaceFeedVersionsFilter | null;
}

export interface ListCapFloorVolSurfaceFeedVersionsResponse {
    result: Result;
    versions: CapFloorVolSurfaceFeed[];
    total: number;
}

export interface GetCapFloorVolSurfaceFeedVersionRequest {
    key: CapFloorVolSurfaceFeedVersionKey;
}

export interface GetCapFloorVolSurfaceFeedVersionResponse {
    result: Result;
    version: CapFloorVolSurfaceFeed | null;
}

export const subjects = {
    list_cap_floor_vol_surface_feeds_request: 'synthetic.v1.cap_floor_vol_surface_feeds.list',
    get_cap_floor_vol_surface_feed_request: 'synthetic.v1.cap_floor_vol_surface_feeds.get',
    get_many_cap_floor_vol_surface_feeds_request:
        'synthetic.v1.cap_floor_vol_surface_feeds.get_many',
    put_cap_floor_vol_surface_feed_request: 'synthetic.v1.cap_floor_vol_surface_feeds.put',
    put_many_cap_floor_vol_surface_feeds_request:
        'synthetic.v1.cap_floor_vol_surface_feeds.put_many',
    delete_cap_floor_vol_surface_feed_request: 'synthetic.v1.cap_floor_vol_surface_feeds.delete',
    delete_many_cap_floor_vol_surface_feeds_request:
        'synthetic.v1.cap_floor_vol_surface_feeds.delete_many',
    list_cap_floor_vol_surface_feed_versions_request:
        'synthetic.v1.cap_floor_vol_surface_feeds_versions.list',
    get_cap_floor_vol_surface_feed_version_request:
        'synthetic.v1.cap_floor_vol_surface_feeds_versions.get',
} as const;
/**
 * Whether a message needs an established session first. An operation that
 * produces the session cannot present one, so a client reads this rather than
 * assuming every call carries a token.
 */
export const requiresSession = {
    list_cap_floor_vol_surface_feeds_request: true,
    get_cap_floor_vol_surface_feed_request: true,
    get_many_cap_floor_vol_surface_feeds_request: true,
    put_cap_floor_vol_surface_feed_request: true,
    put_many_cap_floor_vol_surface_feeds_request: true,
    delete_cap_floor_vol_surface_feed_request: true,
    delete_many_cap_floor_vol_surface_feeds_request: true,
    list_cap_floor_vol_surface_feed_versions_request: true,
    get_cap_floor_vol_surface_feed_version_request: true,
} as const;

/**
 * The subjects this resource's changes are announced on. One payload is
 * addressed by three subjects, because the last segment is the action the
 * payload reports.
 */
export const eventSubjects = {
    created: 'synthetic.v1.events.cap_floor_vol_surface_feeds.created',
    updated: 'synthetic.v1.events.cap_floor_vol_surface_feeds.updated',
    deleted: 'synthetic.v1.events.cap_floor_vol_surface_feeds.deleted',
} as const;
