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
import type { IdentityProvider } from '../domain/identity_provider.js';

export interface IdentityProvidersByHostRequest {
    /**
     * @brief The address the browser was served at.
     *
     * The tenant is resolved from it, and the providers that tenant enables are
     * what the answer carries.
     */
    hostname: string;
}

export interface IdentityProvidersByHostResponse {
    success: boolean;
    message: string;
    /**
     * @brief The stable code a client branches on.
     *
     * Empty when the read answered. @c no_tenant means the address named no
     * tenant this deployment serves, which is a refusal rather than an empty
     * door: the browser is at an address ORE does not know.
     */
    error_code: string;
    /**
     * @brief The providers the tenant enables, in the order its rows name them.
     *
     * Empty when the tenant enables none, which is a deployment with a password
     * alone and not a failure. What travels is the row: the issuer the browser is
     * sent to, the client ORE registered, the scopes it asks for and the name of
     * the secret in the vault that holds the client's secret. The value is not a
     * column, so there is nothing else to withhold.
     */
    providers: IdentityProvider[];
}

export const subjects = {
    identity_providers_by_host_request: 'iam.v1.ops.identity_providers_by_host',
} as const;
/**
 * Whether a message needs an established session first. An operation that
 * produces the session cannot present one, so a client reads this rather than
 * assuming every call carries a token.
 */
export const requiresSession = {
    identity_providers_by_host_request: false,
} as const;
