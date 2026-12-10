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
import type { SwaptionVolSurfaceFeed } from '../domain/swaption_vol_surface_feed.js';
import type { ChangeIntent } from '../../../utility/protocol.js';
import type { Order } from '../../../utility/protocol.js';
import type { Precondition } from '../../../utility/protocol.js';
import type { Result } from '../../../utility/protocol.js';

export interface SwaptionVolSurfaceFeedKey {
    id: string;
}

export interface SwaptionVolSurfaceFeedWrite {
    id: string;
    config_id: string;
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
    skew_reversion: number;
    skew_volatility: number;
    curvature_reversion: number;
    curvature_volatility: number;
    rate_skew_correlation: number;
    segment_correlation: number;
    variance_reversion: number;
    variance_volatility: number;
    noise_scale: number;
    expiries: string;
    terms: string;
    curve_name: string;
}

export interface SwaptionVolSurfaceFeedChange {
    write: SwaptionVolSurfaceFeedWrite;
    precondition: Precondition;
}

export interface SwaptionVolSurfaceFeedRemoval {
    key: SwaptionVolSurfaceFeedKey;
    precondition: Precondition;
}

export interface SwaptionVolSurfaceFeedLookup {
    key: SwaptionVolSurfaceFeedKey;
    swaption_vol_surface_feed: SwaptionVolSurfaceFeed | null;
}

export interface SwaptionVolSurfaceFeedsFilter {
    id_one_of: string[] | null;
}

export interface SwaptionVolSurfaceFeedEvent {
    event_id: string;
    key: SwaptionVolSurfaceFeedKey;
    action: string;
    version: number;
    occurred_at: string;
    correlation_id: string | null;
}

export interface SwaptionVolSurfaceFeedVersionKey {
    swaption_vol_surface_feed: SwaptionVolSurfaceFeedKey;
    version: number;
}

export interface SwaptionVolSurfaceFeedVersionsFilter {
    version: number | null;
    from_version: number | null;
    to_version: number | null;
}

export interface ListSwaptionVolSurfaceFeedsRequest {
    offset: number;
    limit: number;
    order: Order;
    filter: SwaptionVolSurfaceFeedsFilter | null;
    as_of: string | null;
}

export interface ListSwaptionVolSurfaceFeedsResponse {
    result: Result;
    swaption_vol_surface_feeds: SwaptionVolSurfaceFeed[];
    total: number;
}

export interface GetSwaptionVolSurfaceFeedRequest {
    key: SwaptionVolSurfaceFeedKey;
}

export interface GetSwaptionVolSurfaceFeedResponse {
    result: Result;
    swaption_vol_surface_feed: SwaptionVolSurfaceFeed | null;
}

export interface GetManySwaptionVolSurfaceFeedsRequest {
    keys: SwaptionVolSurfaceFeedKey[];
}

export interface GetManySwaptionVolSurfaceFeedsResponse {
    result: Result;
    entries: SwaptionVolSurfaceFeedLookup[];
}

export interface PutSwaptionVolSurfaceFeedRequest {
    change: SwaptionVolSurfaceFeedChange;
    intent: ChangeIntent;
}

export interface PutSwaptionVolSurfaceFeedResponse {
    result: Result;
    swaption_vol_surface_feed: SwaptionVolSurfaceFeed | null;
}

export interface PutManySwaptionVolSurfaceFeedsRequest {
    changes: SwaptionVolSurfaceFeedChange[];
    intent: ChangeIntent;
}

export interface PutManySwaptionVolSurfaceFeedsResponse {
    result: Result;
    swaption_vol_surface_feeds: SwaptionVolSurfaceFeed[];
}

export interface DeleteSwaptionVolSurfaceFeedRequest {
    removal: SwaptionVolSurfaceFeedRemoval;
    intent: ChangeIntent;
}

export interface DeleteSwaptionVolSurfaceFeedResponse {
    result: Result;
}

export interface DeleteManySwaptionVolSurfaceFeedsRequest {
    removals: SwaptionVolSurfaceFeedRemoval[];
    intent: ChangeIntent;
}

export interface DeleteManySwaptionVolSurfaceFeedsResponse {
    result: Result;
}

export interface ListSwaptionVolSurfaceFeedVersionsRequest {
    key: SwaptionVolSurfaceFeedKey;
    offset: number;
    limit: number;
    order: Order;
    filter: SwaptionVolSurfaceFeedVersionsFilter | null;
}

export interface ListSwaptionVolSurfaceFeedVersionsResponse {
    result: Result;
    versions: SwaptionVolSurfaceFeed[];
    total: number;
}

export interface GetSwaptionVolSurfaceFeedVersionRequest {
    key: SwaptionVolSurfaceFeedVersionKey;
}

export interface GetSwaptionVolSurfaceFeedVersionResponse {
    result: Result;
    version: SwaptionVolSurfaceFeed | null;
}

export const subjects = {
    list_swaption_vol_surface_feeds_request: 'synthetic.v1.swaption_vol_surface_feeds.list',
    get_swaption_vol_surface_feed_request: 'synthetic.v1.swaption_vol_surface_feeds.get',
    get_many_swaption_vol_surface_feeds_request: 'synthetic.v1.swaption_vol_surface_feeds.get_many',
    put_swaption_vol_surface_feed_request: 'synthetic.v1.swaption_vol_surface_feeds.put',
    put_many_swaption_vol_surface_feeds_request: 'synthetic.v1.swaption_vol_surface_feeds.put_many',
    delete_swaption_vol_surface_feed_request: 'synthetic.v1.swaption_vol_surface_feeds.delete',
    delete_many_swaption_vol_surface_feeds_request:
        'synthetic.v1.swaption_vol_surface_feeds.delete_many',
    list_swaption_vol_surface_feed_versions_request:
        'synthetic.v1.swaption_vol_surface_feeds_versions.list',
    get_swaption_vol_surface_feed_version_request:
        'synthetic.v1.swaption_vol_surface_feeds_versions.get',
} as const;
/**
 * Whether a message needs an established session first. An operation that
 * produces the session cannot present one, so a client reads this rather than
 * assuming every call carries a token.
 */
export const requiresSession = {
    list_swaption_vol_surface_feeds_request: true,
    get_swaption_vol_surface_feed_request: true,
    get_many_swaption_vol_surface_feeds_request: true,
    put_swaption_vol_surface_feed_request: true,
    put_many_swaption_vol_surface_feeds_request: true,
    delete_swaption_vol_surface_feed_request: true,
    delete_many_swaption_vol_surface_feeds_request: true,
    list_swaption_vol_surface_feed_versions_request: true,
    get_swaption_vol_surface_feed_version_request: true,
} as const;

/**
 * The subjects this resource's changes are announced on. One payload is
 * addressed by three subjects, because the last segment is the action the
 * payload reports.
 */
export const eventSubjects = {
    created: 'synthetic.v1.events.swaption_vol_surface_feeds.created',
    updated: 'synthetic.v1.events.swaption_vol_surface_feeds.updated',
    deleted: 'synthetic.v1.events.swaption_vol_surface_feeds.deleted',
} as const;
