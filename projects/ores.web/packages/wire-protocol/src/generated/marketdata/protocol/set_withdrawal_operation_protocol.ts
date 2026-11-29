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
/**
 * @brief Takes a published set out of use, as a new version of its record.
 *
 * A set already withdrawn, a set a later publish replaced, and a set that was
 * never published are refused, and the refusal says which it found.
 */
export interface WithdrawSetRequest {
    /**
     * @brief The kind of set being withdrawn: `forward` or `surface`.
     *
     * Both kinds are published sets and one apply serves them, because what differs
     * between them is the table the record is read from and the reason code the
     * withdrawal writes. The code names the kind because a screen states which set
     * it is showing, and a caller that named the wrong kind must be told rather than
     * served a set of another kind.
     */
    kind: string;
    /**
     * @brief The publish record that leaves use.
     */
    publish_id: string;
    /**
     * @brief Why the set leaves use, in the catalogue's words.
     *
     * An empty reason is refused: a withdrawal that said nothing would leave the
     * next reader to guess whether the set was wrong, stale or replaced.
     */
    reason_code: string;
    /**
     * @brief What the withdrawing account wants its readers to know.
     */
    comment: string;
    /**
     * @brief The approval request that permitted the act, or empty when none did.
     *
     * A tenant may let a trader withdraw alone or require a second pair of eyes,
     * as it may for a publish. Empty means the tenant let the trader act alone; a
     * named request must be an approved withdrawal request, and one that already
     * ended a set ends nothing else.
     */
    approval_request_id: string;
}

/**
 * @brief What the withdrawal came to, in the words a screen shows.
 *
 * The answer states the withdrawal the record now carries, so the screen that
 * asked draws the new state without a second read.
 */
export interface WithdrawSetResponse {
    /**
     * @brief The record that left use.
     */
    publish_id: string;
    /**
     * @brief The instant the withdrawal's version carries, when the act succeeded.
     */
    withdrawn_at: string | null;
    /**
     * @brief The account that withdrew the set, when the act succeeded.
     */
    withdrawn_by: string;
    success: boolean;
    /**
     * @brief The reason a withdrawal was refused. Empty on success.
     */
    message: string;
}

export const subjects = {
    withdraw_set_request: 'marketdata.v1.ops.withdraw_set',
} as const;
/**
 * Whether a message needs an established session first. An operation that
 * produces the session cannot present one, so a client reads this rather than
 * assuming every call carries a token.
 */
export const requiresSession = {
    withdraw_set_request: true,
} as const;
