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
 * @brief One provider account a person signs in with.
 *
 * The provider is named by its code and not by its row, because a screen draws
 * the door's own name for it. The address is the one the provider stated when
 * the link was made: evidence of what the person linked, never a lookup key.
 */
export interface ExternalLink {
    id: string;
    provider_code: string;
    issuer: string;
    email: string;
    linked_at: string;
    last_used_at: string;
}

/**
 * @brief Proves the caller's own password, without changing anything.
 *
 * The strongest thing a person holds is the password they type, so the acts
 * that widen their account ask for it again: a stolen session must not be
 * enough to attach another provider account to the person it was stolen from.
 * A password is never kept after the answer, and the attempt counts against
 * the account's lockout as a sign-in attempt does.
 */
export interface VerifyMyPasswordRequest {
    password: string;
}

export interface VerifyMyPasswordResponse {
    success: boolean;
    message: string;
    /**
     * @brief The stable code a client branches on.
     *
     * Empty when the password was right. @c password_refused means it was not, and
     * is the same answer for a wrong password and for an account that holds none,
     * so the refusal says nothing about which accounts have passwords.
     */
    error_code: string;
}

/**
 * @brief Attaches a provider account the gateway has already proved to the
 * caller's own account.
 *
 * The issuer and subject are the pair the provider's ID token carried, already
 * validated by the gateway against the provider's published keys. The account
 * is the caller's, named by the token and never by the request, which is what
 * makes a link an act of the person rather than of a caller.
 */
export interface LinkExternalAccountRequest {
    issuer: string;
    subject: string;
    email: string;
    email_verified: boolean;
}

export interface LinkExternalAccountResponse {
    success: boolean;
    message: string;
    /**
     * @brief The stable code a client branches on.
     *
     * @c provider_not_offered is a provider this tenant does not enable,
     * @c address_unverified an address the provider has not confirmed,
     * @c already_linked the pair already attached to this account, and
     * @c another_account the pair already attached to somebody else. The last is
     * the one that matters: a link belongs to one account in a tenant, and moving
     * it is never done by following an address.
     */
    error_code: string;
    link_id: string;
}

export interface ListExternalLinksRequest {}

export interface ListExternalLinksResponse {
    success: boolean;
    message: string;
    /**
     * @brief The stable code a client branches on, empty when the links were read.
     *
     * @c unauthorized says the session this read travelled with is no longer one
     * IAM accepts, which is a different answer from a read that failed: the gateway
     * tells the browser to sign in again rather than that its links are unreadable.
     */
    error_code: string;
    links: ExternalLink[];
}

/**
 * @brief Removes one of the caller's own links.
 *
 * Refused when it is the last way in: an account with no password credential
 * and no other link would be reachable by nobody, so the removal is answered
 * rather than done.
 */
export interface UnlinkExternalAccountRequest {
    link_id: string;
}

export interface UnlinkExternalAccountResponse {
    success: boolean;
    message: string;
    /**
     * @brief The stable code a client branches on.
     *
     * @c not_found is a link this account does not hold, which is also the answer
     * for a link that belongs to somebody else. @c last_way_in is a removal the
     * deployment refused because it would leave the account with no way to sign
     * in.
     */
    error_code: string;
}

export const subjects = {
    verify_my_password_request: 'iam.v1.ops.verify_my_password',
    link_external_account_request: 'iam.v1.ops.link_external_account',
    list_external_links_request: 'iam.v1.ops.list_external_links',
    unlink_external_account_request: 'iam.v1.ops.unlink_external_account',
} as const;
/**
 * Whether a message needs an established session first. An operation that
 * produces the session cannot present one, so a client reads this rather than
 * assuming every call carries a token.
 */
export const requiresSession = {
    verify_my_password_request: true,
    link_external_account_request: true,
    list_external_links_request: true,
    unlink_external_account_request: true,
} as const;
