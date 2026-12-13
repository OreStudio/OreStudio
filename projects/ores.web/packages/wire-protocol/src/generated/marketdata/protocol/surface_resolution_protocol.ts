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
import type { SurfaceResolution } from '../domain/surface_resolution.js';
import type { Order } from '../../../utility/protocol.js';
import type { Result } from '../../../utility/protocol.js';

export interface SurfaceResolutionKey {
    id: string;
}

export interface SurfaceResolutionLookup {
    key: SurfaceResolutionKey;
    surface_resolution: SurfaceResolution | null;
}

export interface SurfaceResolutionsFilter {
    blueprint_id: string | null;
    as_of: string | null;
    resolution_kind: string | null;
    party_id: string | null;
    surface_kind: string | null;
    id_one_of: string[] | null;
    blueprint_id_one_of: string[] | null;
    as_of_one_of: string[] | null;
    resolution_kind_one_of: string[] | null;
    party_id_one_of: string[] | null;
    surface_kind_one_of: string[] | null;
    as_of_from: string | null;
    as_of_to: string | null;
}

export interface SurfaceResolutionEvent {
    event_id: string;
    key: SurfaceResolutionKey;
    action: string;
    version: number;
    occurred_at: string;
    correlation_id: string | null;
}

export interface SurfaceResolutionVersionKey {
    surface_resolution: SurfaceResolutionKey;
    version: number;
}

export interface SurfaceResolutionVersionsFilter {
    version: number | null;
    from_version: number | null;
    to_version: number | null;
}

export interface ListSurfaceResolutionsRequest {
    offset: number;
    limit: number;
    order: Order;
    filter: SurfaceResolutionsFilter | null;
    as_of: string | null;
}

export interface ListSurfaceResolutionsResponse {
    result: Result;
    resolutions: SurfaceResolution[];
    total: number;
}

export interface GetSurfaceResolutionRequest {
    key: SurfaceResolutionKey;
}

export interface GetSurfaceResolutionResponse {
    result: Result;
    surface_resolution: SurfaceResolution | null;
}

export interface GetManySurfaceResolutionsRequest {
    keys: SurfaceResolutionKey[];
}

export interface GetManySurfaceResolutionsResponse {
    result: Result;
    entries: SurfaceResolutionLookup[];
}

export interface ListSurfaceResolutionVersionsRequest {
    key: SurfaceResolutionKey;
    offset: number;
    limit: number;
    order: Order;
    filter: SurfaceResolutionVersionsFilter | null;
}

export interface ListSurfaceResolutionVersionsResponse {
    result: Result;
    versions: SurfaceResolution[];
    total: number;
}

export interface GetSurfaceResolutionVersionRequest {
    key: SurfaceResolutionVersionKey;
}

export interface GetSurfaceResolutionVersionResponse {
    result: Result;
    version: SurfaceResolution | null;
}

export const subjects = {
    list_surface_resolutions_request: 'marketdata.v1.surface_resolutions.list',
    get_surface_resolution_request: 'marketdata.v1.surface_resolutions.get',
    get_many_surface_resolutions_request: 'marketdata.v1.surface_resolutions.get_many',
    list_surface_resolution_versions_request: 'marketdata.v1.surface_resolutions_versions.list',
    get_surface_resolution_version_request: 'marketdata.v1.surface_resolutions_versions.get',
} as const;
/**
 * Whether a message needs an established session first. An operation that
 * produces the session cannot present one, so a client reads this rather than
 * assuming every call carries a token.
 */
export const requiresSession = {
    list_surface_resolutions_request: true,
    get_surface_resolution_request: true,
    get_many_surface_resolutions_request: true,
    list_surface_resolution_versions_request: true,
    get_surface_resolution_version_request: true,
} as const;

/**
 * The subjects this resource's changes are announced on. One payload is
 * addressed by three subjects, because the last segment is the action the
 * payload reports.
 */
export const eventSubjects = {
    created: 'marketdata.v1.events.surface_resolutions.created',
    updated: 'marketdata.v1.events.surface_resolutions.updated',
    deleted: 'marketdata.v1.events.surface_resolutions.deleted',
} as const;
