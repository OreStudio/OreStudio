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

/**
 * @brief The withdrawal that names a fixing, where one waits or was approved.
 */
export interface PartyFixingWithdrawalState {
    /**
     * @brief The request that asks for the fixing to leave force, or empty.
     */
    request_id: string;
    /**
     * @brief The state of that request: waiting, held or approved. Empty when none.
     */
    state: string;
}

/**
 * @brief One fixing a party stated, with the state it stands in.
 *
 * The state is the database's, read where the day's own read decides which
 * statement is in force, so a list and a day never disagree.
 */
export interface PartyFixingState {
    /**
     * @brief The approval request that states the fixing, which is its identity.
     */
    request_id: string;
    /**
     * @brief The party the fixing is stated for.
     */
    party_id: string;
    /**
     * @brief The fixing the value is for, as its oresmd address.
     */
    oresmd_uri: string;
    /**
     * @brief The asset class the address names, such as fx or ir.
     */
    asset_class: string;
    /**
     * @brief The day the value fixes.
     */
    fixing_date: string;
    /**
     * @brief The value, as a decimal string.
     */
    value: string;
    /**
     * @brief Why the party stated the value.
     */
    reason_code: string;
    /**
     * @brief Where the value came from, in the person's own words.
     */
    explanation: string;
    /**
     * @brief The person who stated the fixing.
     */
    stated_by: string;
    /**
     * @brief When the fixing was stated.
     */
    stated_at: string;
    /**
     * @brief The state the fixing stands in.
     *
     * It is waiting or held while its request waits; in_force, overridden or
     * out_of_force once a second person authorised it; and otherwise the state
     * its request closed in, as the inbox names it.
     */
    state: string;
    /**
     * @brief When a second person authorised the fixing, if one did.
     */
    authorised_at: string | null;
    /**
     * @brief The request that asks for the fixing to leave force, and its state.
     */
    withdrawal: PartyFixingWithdrawalState;
    /**
     * @brief The platform's value of the same day, as a decimal string.
     *
     * Empty when no fixing the session reads holds the day, which is a day the party
     * fixed and the platform did not.
     */
    platform_value: string;
    /**
     * @brief Why the platform's value is empty, or empty when nothing stands in its way.
     *
     * not_subscribed when the installation holds a series of the address and no
     * party the session sees subscribes to a source of it.
     */
    platform_reason: string;
    /**
     * @brief The rule that approved the request without a person, or empty.
     *
     * A fixing a tenant's policy approved is in force and no second person read
     * it, so a screen says so.
     */
    auto_approval_code: string;
}

/**
 * @brief Asks for every fixing a party stated, with the state of each.
 */
export interface ListPartyFixingStatesRequest {
    /**
     * @brief The party to list, or empty for the session's party.
     */
    party_id: string;
    /**
     * @brief The asset class to list, such as fx or ir, or empty for every one.
     *
     * An FX desk and a rates desk each work their own fixings, so a screen asks
     * for one class. The class is the address's own: the part after the scheme.
     */
    asset_class: string;
}

/**
 * @brief The party's fixings, the latest day first.
 */
export interface ListPartyFixingStatesResponse {
    /**
     * @brief One row for every fixing the party stated.
     */
    fixings: PartyFixingState[];
    success: boolean;
    /**
     * @brief The reason the list was refused. Empty on success.
     */
    message: string;
}

/**
 * @brief The fixing an approval request is about, as a decider reads it.
 *
 * A statement's request is about the fixing it states. A withdrawal's request is
 * about the fixing it asks to take out of force, and carries its own reason and
 * explanation beside that fixing's.
 */
export interface PartyFixingSubject {
    /**
     * @brief The approval request the subject answers.
     */
    request_id: string;
    /**
     * @brief The fixing the request is about, as the list states it.
     *
     * For a statement its request is the one asked about. For a withdrawal it is
     * the request that states the fixing the withdrawal names.
     */
    fixing: PartyFixingState;
    /**
     * @brief The name of the party the fixing belongs to.
     */
    party_name: string;
    /**
     * @brief What the day reads for the party now. Empty when nothing holds it.
     */
    reads_value: string;
    /**
     * @brief Whose value that is: party or platform. Empty when nothing holds the day.
     */
    reads_source: string;
    /**
     * @brief Why the fixing is to leave force. Empty for a statement.
     */
    withdrawal_reason_code: string;
    /**
     * @brief The withdrawal's explanation. Empty for a statement.
     */
    withdrawal_explanation: string;
}

/**
 * @brief Asks for the fixing each request of a page is about.
 *
 * One read answers a page. A request of another kind, or about a fixing the
 * session may not read, is answered no row.
 */
export interface ListPartyFixingSubjectsRequest {
    /**
     * @brief The approval requests to answer.
     */
    request_ids: string[];
}

/**
 * @brief The fixing of each request that has one.
 */
export interface ListPartyFixingSubjectsResponse {
    /**
     * @brief One row for every request that is about a party fixing.
     */
    subjects: PartyFixingSubject[];
    success: boolean;
    /**
     * @brief The reason the read was refused. Empty on success.
     */
    message: string;
}

export const subjects = {
    state_party_fixing_request: 'marketdata.v1.ops.state_party_fixing',
    withdraw_party_fixing_request: 'marketdata.v1.ops.withdraw_party_fixing',
    list_party_fixing_states_request: 'marketdata.v1.ops.list_party_fixing_states',
    list_party_fixing_subjects_request: 'marketdata.v1.ops.list_party_fixing_subjects',
} as const;
/**
 * Whether a message needs an established session first. An operation that
 * produces the session cannot present one, so a client reads this rather than
 * assuming every call carries a token.
 */
export const requiresSession = {
    state_party_fixing_request: true,
    withdraw_party_fixing_request: true,
    list_party_fixing_states_request: true,
    list_party_fixing_subjects_request: true,
} as const;
