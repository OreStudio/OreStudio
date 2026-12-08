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
import type { PortfolioChange } from '../domain/portfolio_change.js';
import type { Order } from '../../../utility/protocol.js';
import type { Result } from '../../../utility/protocol.js';
import type { Scope } from '../../../utility/protocol.js';

export interface PortfolioChangeKey {
    id: string;
}

export interface PortfolioChangeLookup {
    key: PortfolioChangeKey;
    portfolio_change: PortfolioChange | null;
}

export interface PortfolioChangesFilter {
    request_id: string | null;
    status: string | null;
    id_one_of: string[] | null;
    request_id_one_of: string[] | null;
    status_one_of: string[] | null;
    search: string | null;
}

export interface PortfolioChangeEvent {
    event_id: string;
    key: PortfolioChangeKey;
    action: string;
    version: number;
    occurred_at: string;
    correlation_id: string | null;
}

export interface PortfolioChangeVersionKey {
    portfolio_change: PortfolioChangeKey;
    version: number;
}

export interface PortfolioChangeVersionsFilter {
    version: number | null;
    from_version: number | null;
    to_version: number | null;
}

export interface ListPortfolioChangesRequest {
    offset: number;
    limit: number;
    order: Order;
    filter: PortfolioChangesFilter | null;
    as_of: string | null;
}

export interface ListPortfolioChangesResponse {
    result: Result;
    portfolio_changes: PortfolioChange[];
    total: number;
}

export interface GetPortfolioChangeRequest {
    key: PortfolioChangeKey;
}

export interface GetPortfolioChangeResponse {
    result: Result;
    portfolio_change: PortfolioChange | null;
}

export interface GetManyPortfolioChangesRequest {
    keys: PortfolioChangeKey[];
}

export interface GetManyPortfolioChangesResponse {
    result: Result;
    entries: PortfolioChangeLookup[];
}

export interface ListByRequestIdPortfolioChangesRequest {
    request_id: string;
    scope: Scope;
    offset: number;
    limit: number;
    order: Order;
    filter: PortfolioChangesFilter | null;
}

export interface ListByRequestIdPortfolioChangesResponse {
    result: Result;
    portfolio_changes: PortfolioChange[];
    total: number;
}

export interface ListPortfolioChangeVersionsRequest {
    key: PortfolioChangeKey;
    offset: number;
    limit: number;
    order: Order;
    filter: PortfolioChangeVersionsFilter | null;
}

export interface ListPortfolioChangeVersionsResponse {
    result: Result;
    versions: PortfolioChange[];
    total: number;
}

export interface GetPortfolioChangeVersionRequest {
    key: PortfolioChangeVersionKey;
}

export interface GetPortfolioChangeVersionResponse {
    result: Result;
    version: PortfolioChange | null;
}

export const subjects = {
    list_portfolio_changes_request: 'refdata.v1.portfolio_changes.list',
    get_portfolio_change_request: 'refdata.v1.portfolio_changes.get',
    get_many_portfolio_changes_request: 'refdata.v1.portfolio_changes.get_many',
    list_by_request_id_portfolio_changes_request: 'refdata.v1.portfolio_changes.list_by_request_id',
    list_portfolio_change_versions_request: 'refdata.v1.portfolio_changes_versions.list',
    get_portfolio_change_version_request: 'refdata.v1.portfolio_changes_versions.get',
} as const;
/**
 * Whether a message needs an established session first. An operation that
 * produces the session cannot present one, so a client reads this rather than
 * assuming every call carries a token.
 */
export const requiresSession = {
    list_portfolio_changes_request: true,
    get_portfolio_change_request: true,
    get_many_portfolio_changes_request: true,
    list_by_request_id_portfolio_changes_request: true,
    list_portfolio_change_versions_request: true,
    get_portfolio_change_version_request: true,
} as const;

/**
 * The subjects this resource's changes are announced on. One payload is
 * addressed by three subjects, because the last segment is the action the
 * payload reports.
 */
export const eventSubjects = {
    created: 'refdata.v1.events.portfolio_changes.created',
    updated: 'refdata.v1.events.portfolio_changes.updated',
    deleted: 'refdata.v1.events.portfolio_changes.deleted',
} as const;
