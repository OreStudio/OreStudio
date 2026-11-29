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
import type { Publication } from '../domain/publication.js';
import type { Order } from '../../../utility/protocol.js';
import type { Result } from '../../../utility/protocol.js';

export interface PublicationKey {
    id: string;
}

export interface PublicationLookup {
    key: PublicationKey;
    publication: Publication | null;
}

export interface PublicationsFilter {
    party_id: string | null;
    published_at: string | null;
    id_one_of: string[] | null;
    party_id_one_of: string[] | null;
    published_at_one_of: string[] | null;
    published_at_from: string | null;
    published_at_to: string | null;
}

export interface PublicationEvent {
    event_id: string;
    key: PublicationKey;
    action: string;
    version: number;
    occurred_at: string;
    correlation_id: string | null;
}

export interface PublicationVersionKey {
    publication: PublicationKey;
    version: number;
}

export interface PublicationVersionsFilter {
    version: number | null;
    from_version: number | null;
    to_version: number | null;
}

export interface ListPublicationsRequest {
    offset: number;
    limit: number;
    order: Order;
    filter: PublicationsFilter | null;
    as_of: string | null;
}

export interface ListPublicationsResponse {
    result: Result;
    publications: Publication[];
    total: number;
}

export interface GetPublicationRequest {
    key: PublicationKey;
}

export interface GetPublicationResponse {
    result: Result;
    publication: Publication | null;
}

export interface GetManyPublicationsRequest {
    keys: PublicationKey[];
}

export interface GetManyPublicationsResponse {
    result: Result;
    entries: PublicationLookup[];
}

export interface ListPublicationVersionsRequest {
    key: PublicationKey;
    offset: number;
    limit: number;
    order: Order;
    filter: PublicationVersionsFilter | null;
}

export interface ListPublicationVersionsResponse {
    result: Result;
    versions: Publication[];
    total: number;
}

export interface GetPublicationVersionRequest {
    key: PublicationVersionKey;
}

export interface GetPublicationVersionResponse {
    result: Result;
    version: Publication | null;
}

export const subjects = {
    list_publications_request: 'marketdata.v1.publications.list',
    get_publication_request: 'marketdata.v1.publications.get',
    get_many_publications_request: 'marketdata.v1.publications.get_many',
    list_publication_versions_request: 'marketdata.v1.publications_versions.list',
    get_publication_version_request: 'marketdata.v1.publications_versions.get',
} as const;
/**
 * Whether a message needs an established session first. An operation that
 * produces the session cannot present one, so a client reads this rather than
 * assuming every call carries a token.
 */
export const requiresSession = {
    list_publications_request: true,
    get_publication_request: true,
    get_many_publications_request: true,
    list_publication_versions_request: true,
    get_publication_version_request: true,
} as const;

/**
 * The subjects this resource's changes are announced on. One payload is
 * addressed by three subjects, because the last segment is the action the
 * payload reports.
 */
export const eventSubjects = {
    created: 'marketdata.v1.events.publications.created',
    updated: 'marketdata.v1.events.publications.updated',
    deleted: 'marketdata.v1.events.publications.deleted',
} as const;
