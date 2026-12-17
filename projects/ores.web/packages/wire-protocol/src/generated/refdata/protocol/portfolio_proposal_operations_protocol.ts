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
import type { Result } from '../../../utility/protocol.js';

/**
 * @brief What the real write said about one proposed line.
 *
 * The refusal is empty when the write would stand. The columns are the ones
 * the line changes, which is what the policy reads to name the parts.
 */
export interface PortfolioLineOutcome {
    line_no: number;
    operation: string;
    entity_id: string;
    columns: string[];
    refusal: string;
    /**
     * @brief The parts the policy names for this line alone, which decide it. The
     * request needs the union over its lines.
     */
    part_codes: string[];
}

/**
 * @brief Runs each proposed line through the real write and writes nothing.
 *
 * A put line needs the permission to write portfolios, a delete line the permission
 * to delete them. The lines are checked in order inside one transaction that is
 * never committed.
 */
export interface PreviewPortfolioChangesRequest {
    /**
     * @brief The proposed writes. The request, line number and part of a line are
     * not read: the server numbers the lines and the policy names the parts.
     */
    lines: PortfolioChange[];
}

export interface PreviewPortfolioChangesResponse {
    result: Result;
    lines: PortfolioLineOutcome[];
    /**
     * @brief The parts the policy needs for the lines together. Empty when no
     * policy row gates them.
     */
    part_codes: string[];
}

/**
 * @brief Holds the proposed lines in an approval request.
 *
 * Previews first. A refused line, or lines no policy row gates, raise nothing.
 */
export interface RaisePortfolioChangesRequest {
    /**
     * @brief Why the person asks, in their words.
     */
    reason: string;
    lines: PortfolioChange[];
}

export interface RaisePortfolioChangesResponse {
    result: Result;
    /**
     * @brief The id of the request as raised, when the outcome is ok. The inbox
     * operations read the request itself.
     */
    request_id: string | null;
    lines: PortfolioLineOutcome[];
    part_codes: string[];
}

/**
 * @brief One column of a proposed line beside the live portfolio's value.
 *
 * The values are text whatever the column's type, because a screen draws them
 * and does not compute with them. The before is empty when the line creates
 * the portfolio.
 */
export interface PortfolioFieldDelta {
    name: string;
    before: string;
    after: string;
    changed: boolean;
}

/**
 * @brief One line of a request as the decider reads it: the operation, the portfolio
 * it names, and each column beside the live value.
 */
export interface PortfolioChangeDelta {
    line_no: number;
    operation: string;
    entity_id: string;
    base_version: number;
    applied: boolean;
    fields: PortfolioFieldDelta[];
}

/**
 * @brief Reads the lines a request holds, each beside the live portfolio.
 *
 * Answered to the person who raised the request, to whoever may decide its
 * kind, and to whoever may read the tenant's requests. Answered as not found
 * otherwise, as opening the request is.
 */
export interface GetPortfolioChangesRequest {
    request_id: string;
}

export interface GetPortfolioChangesResponse {
    result: Result;
    /**
     * @brief The lines in line order.
     */
    changes: PortfolioChangeDelta[];
}

/**
 * @brief Runs the lines a request holds through the real write again and
 * writes nothing.
 *
 * The live portfolio may have moved since the request was raised, so the checks a
 * decider reads are run now. Answered to the same callers as the lines are.
 */
export interface RecheckPortfolioChangesRequest {
    request_id: string;
}

export interface RecheckPortfolioChangesResponse {
    result: Result;
    lines: PortfolioLineOutcome[];
    part_codes: string[];
}

export const subjects = {
    preview_portfolio_changes_request: 'refdata.v1.ops.preview_portfolio_changes',
    raise_portfolio_changes_request: 'refdata.v1.ops.raise_portfolio_changes',
    get_portfolio_changes_request: 'refdata.v1.ops.get_portfolio_changes',
    recheck_portfolio_changes_request: 'refdata.v1.ops.recheck_portfolio_changes',
} as const;
/**
 * Whether a message needs an established session first. An operation that
 * produces the session cannot present one, so a client reads this rather than
 * assuming every call carries a token.
 */
export const requiresSession = {
    preview_portfolio_changes_request: true,
    raise_portfolio_changes_request: true,
    get_portfolio_changes_request: true,
    recheck_portfolio_changes_request: true,
} as const;
