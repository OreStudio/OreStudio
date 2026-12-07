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
 * @brief States the value a party fixes a day at, for a second person to authorise.
 *
 * The fixing is not in force when this answers: it waits on a decider who is
 * not the caller. A statement for a party, fixing and day that already has one
 * waiting is refused, and the refusal names the request that waits.
 */
export interface StatePartyFixingRequest {
    /**
     * @brief The party the fixing is stated for, or empty for the session's party.
     */
    party_id: string;
    /**
     * @brief The fixing the value is for, as the oresmd address a floating leg names.
     */
    oresmd_uri: string;
    /**
     * @brief The day the value fixes.
     */
    fixing_date: string;
    /**
     * @brief The value, as a decimal string.
     */
    value: string;
    /**
     * @brief Why the party states the value: a change reason of the fixing category.
     */
    reason_code: string;
    /**
     * @brief Where the value came from, in the person's own words.
     *
     * An empty explanation is refused: the person who authorises a value the
     * platform did not observe reads this to decide.
     */
    explanation: string;
}

/**
 * @brief What the statement came to, in the words a screen shows.
 */
export interface StatePartyFixingResponse {
    /**
     * @brief The approval request the statement raised, when it succeeded.
     */
    request_id: string;
    /**
     * @brief The state the request was raised in, when it succeeded.
     *
     * It is waiting unless the tenant's approvals mode closed it as it was raised.
     */
    state_code: string;
    success: boolean;
    /**
     * @brief The reason a statement was refused. Empty on success.
     */
    message: string;
}

/**
 * @brief Asks for an authorised party fixing to be taken out of force.
 *
 * The fixing stays in force when this answers: the withdrawal waits on a
 * decider who is not the caller. A fixing that is not in force, or that a
 * withdrawal already names, is refused, and the refusal says which it found.
 */
export interface WithdrawPartyFixingRequest {
    /**
     * @brief The approval request of the fixing to take out of force.
     */
    fixing_request_id: string;
    /**
     * @brief Why the fixing leaves force: a change reason of the fixing category.
     */
    reason_code: string;
    /**
     * @brief Why the fixing leaves force, in the person's own words.
     */
    explanation: string;
}

/**
 * @brief What the withdrawal came to, in the words a screen shows.
 */
export interface WithdrawPartyFixingResponse {
    /**
     * @brief The approval request the withdrawal raised, when it succeeded.
     */
    request_id: string;
    /**
     * @brief The state the request was raised in, when it succeeded.
     */
    state_code: string;
    success: boolean;
    /**
     * @brief The reason a withdrawal was refused. Empty on success.
     */
    message: string;
}

export const subjects = {
    state_party_fixing_request: 'marketdata.v1.ops.state_party_fixing',
    withdraw_party_fixing_request: 'marketdata.v1.ops.withdraw_party_fixing',
} as const;
/**
 * Whether a message needs an established session first. An operation that
 * produces the session cannot present one, so a client reads this rather than
 * assuming every call carries a token.
 */
export const requiresSession = {
    state_party_fixing_request: true,
    withdraw_party_fixing_request: true,
} as const;
