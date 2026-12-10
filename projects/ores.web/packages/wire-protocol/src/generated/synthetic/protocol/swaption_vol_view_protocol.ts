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
import type { SwaptionVolView } from '../domain/swaption_vol_view.js';
import type { ChangeIntent } from '../../../utility/protocol.js';
import type { Order } from '../../../utility/protocol.js';
import type { Precondition } from '../../../utility/protocol.js';
import type { Result } from '../../../utility/protocol.js';

export interface SwaptionVolViewKey {
    id: string;
}

export interface SwaptionVolViewWrite {
    id: string;
    feed_id: string;
    contributor_id: string;
    config_id: string;
    folder_id: string | null;
    source_name: string;
    enabled: boolean;
    auto_start: boolean;
}

export interface SwaptionVolViewChange {
    write: SwaptionVolViewWrite;
    precondition: Precondition;
}

export interface SwaptionVolViewRemoval {
    key: SwaptionVolViewKey;
    precondition: Precondition;
}

export interface SwaptionVolViewLookup {
    key: SwaptionVolViewKey;
    swaption_vol_view: SwaptionVolView | null;
}

export interface SwaptionVolViewsFilter {
    feed_id: string | null;
    contributor_id: string | null;
    id_one_of: string[] | null;
    feed_id_one_of: string[] | null;
    contributor_id_one_of: string[] | null;
}

export interface SwaptionVolViewEvent {
    event_id: string;
    key: SwaptionVolViewKey;
    action: string;
    version: number;
    occurred_at: string;
    correlation_id: string | null;
}

export interface SwaptionVolViewVersionKey {
    swaption_vol_view: SwaptionVolViewKey;
    version: number;
}

export interface SwaptionVolViewVersionsFilter {
    version: number | null;
    from_version: number | null;
    to_version: number | null;
}

export interface ListSwaptionVolViewsRequest {
    offset: number;
    limit: number;
    order: Order;
    filter: SwaptionVolViewsFilter | null;
    as_of: string | null;
}

export interface ListSwaptionVolViewsResponse {
    result: Result;
    swaption_vol_views: SwaptionVolView[];
    total: number;
}

export interface GetSwaptionVolViewRequest {
    key: SwaptionVolViewKey;
}

export interface GetSwaptionVolViewResponse {
    result: Result;
    swaption_vol_view: SwaptionVolView | null;
}

export interface GetManySwaptionVolViewsRequest {
    keys: SwaptionVolViewKey[];
}

export interface GetManySwaptionVolViewsResponse {
    result: Result;
    entries: SwaptionVolViewLookup[];
}

export interface PutSwaptionVolViewRequest {
    change: SwaptionVolViewChange;
    intent: ChangeIntent;
}

export interface PutSwaptionVolViewResponse {
    result: Result;
    swaption_vol_view: SwaptionVolView | null;
}

export interface PutManySwaptionVolViewsRequest {
    changes: SwaptionVolViewChange[];
    intent: ChangeIntent;
}

export interface PutManySwaptionVolViewsResponse {
    result: Result;
    swaption_vol_views: SwaptionVolView[];
}

export interface DeleteSwaptionVolViewRequest {
    removal: SwaptionVolViewRemoval;
    intent: ChangeIntent;
}

export interface DeleteSwaptionVolViewResponse {
    result: Result;
}

export interface DeleteManySwaptionVolViewsRequest {
    removals: SwaptionVolViewRemoval[];
    intent: ChangeIntent;
}

export interface DeleteManySwaptionVolViewsResponse {
    result: Result;
}

export interface ListSwaptionVolViewVersionsRequest {
    key: SwaptionVolViewKey;
    offset: number;
    limit: number;
    order: Order;
    filter: SwaptionVolViewVersionsFilter | null;
}

export interface ListSwaptionVolViewVersionsResponse {
    result: Result;
    versions: SwaptionVolView[];
    total: number;
}

export interface GetSwaptionVolViewVersionRequest {
    key: SwaptionVolViewVersionKey;
}

export interface GetSwaptionVolViewVersionResponse {
    result: Result;
    version: SwaptionVolView | null;
}

export const subjects = {
    list_swaption_vol_views_request: 'synthetic.v1.swaption_vol_views.list',
    get_swaption_vol_view_request: 'synthetic.v1.swaption_vol_views.get',
    get_many_swaption_vol_views_request: 'synthetic.v1.swaption_vol_views.get_many',
    put_swaption_vol_view_request: 'synthetic.v1.swaption_vol_views.put',
    put_many_swaption_vol_views_request: 'synthetic.v1.swaption_vol_views.put_many',
    delete_swaption_vol_view_request: 'synthetic.v1.swaption_vol_views.delete',
    delete_many_swaption_vol_views_request: 'synthetic.v1.swaption_vol_views.delete_many',
    list_swaption_vol_view_versions_request: 'synthetic.v1.swaption_vol_views_versions.list',
    get_swaption_vol_view_version_request: 'synthetic.v1.swaption_vol_views_versions.get',
} as const;
/**
 * Whether a message needs an established session first. An operation that
 * produces the session cannot present one, so a client reads this rather than
 * assuming every call carries a token.
 */
export const requiresSession = {
    list_swaption_vol_views_request: true,
    get_swaption_vol_view_request: true,
    get_many_swaption_vol_views_request: true,
    put_swaption_vol_view_request: true,
    put_many_swaption_vol_views_request: true,
    delete_swaption_vol_view_request: true,
    delete_many_swaption_vol_views_request: true,
    list_swaption_vol_view_versions_request: true,
    get_swaption_vol_view_version_request: true,
} as const;

/**
 * The subjects this resource's changes are announced on. One payload is
 * addressed by three subjects, because the last segment is the action the
 * payload reports.
 */
export const eventSubjects = {
    created: 'synthetic.v1.events.swaption_vol_views.created',
    updated: 'synthetic.v1.events.swaption_vol_views.updated',
    deleted: 'synthetic.v1.events.swaption_vol_views.deleted',
} as const;
