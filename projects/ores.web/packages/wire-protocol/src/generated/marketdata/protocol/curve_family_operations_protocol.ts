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
 * @brief One member of a curve family, and the state of its last build.
 *
 * The level is the plan's: zero for a member that reads no other member, one
 * for a member that reads a level-zero member. A member the plan cannot place
 * has no level, and blocked_by names the input that keeps it out.
 */
export interface CurveFamilyMember {
    config_id: string;
    name: string;
    curve_family_role: string;
    funding_basis_code: string;
    index_tenor: string;
    discount_config_id: string;
    output_series_id: string;
    level: number | null;
    blocked_by: string;
    candidate_as_of: string | null;
    candidate_failure: string;
    published_as_of: string | null;
    published_at: string | null;
}

/**
 * @brief One family of a currency: its basis, its anchor and how many members
 * it holds.
 *
 * A projection whose anchor is not among the currency's blueprints forms no
 * family; it is a member the plan cannot place.
 */
export interface CurveFamily {
    funding_basis_code: string;
    anchor_config_id: string;
    anchor_name: string;
    member_count: number;
}

/**
 * @brief One edge of the build plan: @c config_id reads @c input_config_id.
 */
export interface CurveFamilyEdge {
    config_id: string;
    input_config_id: string;
}

/**
 * @brief One member of a family build: solved, deferred or failed, and why.
 */
export interface CurveFamilyBuildOutcome {
    config_id: string;
    name: string;
    state: string;
    reason: string;
}

/**
 * @brief The curve families one party holds in one currency.
 *
 * The party is the caller's own when the request names none. A currency left
 * empty answers with the currencies the party holds blueprints in and no
 * family, so a screen opens on the list before a currency is chosen.
 */
export interface GetCurrencyCurveFamiliesRequest {
    currency_code: string;
    party_id: string;
}

/**
 * @brief A currency's families, their members in plan order, and the edges.
 */
export interface GetCurrencyCurveFamiliesResponse {
    currency_code: string;
    currencies: string[];
    families: CurveFamily[];
    members: CurveFamilyMember[];
    edges: CurveFamilyEdge[];
    success: boolean;
    message: string;
}

/**
 * @brief Builds every blueprint one party holds in one currency, now.
 *
 * The build solves the members in the plan's order and stores each solved
 * member as a candidate. It publishes nothing: a candidate waits for the
 * decision that publishes it.
 */
export interface BuildCurveFamilyRequest {
    currency_code: string;
    party_id: string;
}

/**
 * @brief What each member's build came to, in the plan's order.
 */
export interface BuildCurveFamilyResponse {
    outcomes: CurveFamilyBuildOutcome[];
    success: boolean;
    message: string;
}

/**
 * @brief Builds a projection of the currency as a member of a family, in
 * memory, and writes nothing.
 *
 * The member is the source projection discounting off the anchor. The check
 * builds the anchor and the member from today's quotes and says whether the
 * member solves, and when it does not, which input keeps it out.
 */
export interface CheckCurveFamilyMemberRequest {
    party_id: string;
    anchor_config_id: string;
    source_config_id: string;
}

/**
 * @brief Whether the member would solve, and why not when it would not.
 */
export interface CheckCurveFamilyMemberResponse {
    outcome: CurveFamilyBuildOutcome;
    success: boolean;
    message: string;
}

/**
 * @brief Adds the source projection to the anchor's family, as a new blueprint.
 *
 * The add checks the member first and refuses one that would not solve. It
 * then starts a workflow that writes the member's output series and its
 * blueprint, and answers with the run, not with the member: the member exists
 * once the run completes.
 */
export interface AddCurveFamilyMemberRequest {
    party_id: string;
    anchor_config_id: string;
    source_config_id: string;
    name: string;
    change_reason_code: string;
    change_commentary: string;
}

/**
 * @brief The run that adds the member, and the identifier the member will have.
 */
export interface AddCurveFamilyMemberResponse {
    config_id: string;
    workflow_instance_id: string;
    success: boolean;
    message: string;
}

export const subjects = {
    get_currency_curve_families_request: 'marketdata.v1.ops.get_currency_curve_families',
    build_curve_family_request: 'marketdata.v1.ops.build_curve_family',
    check_curve_family_member_request: 'marketdata.v1.ops.check_curve_family_member',
    add_curve_family_member_request: 'marketdata.v1.ops.add_curve_family_member',
} as const;
/**
 * Whether a message needs an established session first. An operation that
 * produces the session cannot present one, so a client reads this rather than
 * assuming every call carries a token.
 */
export const requiresSession = {
    get_currency_curve_families_request: true,
    build_curve_family_request: true,
    check_curve_family_member_request: true,
    add_curve_family_member_request: true,
} as const;
