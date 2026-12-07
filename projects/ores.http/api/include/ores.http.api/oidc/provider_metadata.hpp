/* -*- mode: c++; tab-width: 4; c-basic-offset: 4; indent-tabs-mode: nil -*-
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
#ifndef ORES_HTTP_API_OIDC_PROVIDER_METADATA_HPP
#define ORES_HTTP_API_OIDC_PROVIDER_METADATA_HPP

#include "ores.http.api/export.hpp"
#include <expected>
#include <string>
#include <string_view>

namespace ores::http::oidc {

/**
 * @brief The part of a provider's discovery document a sign-in needs.
 *
 * OpenID Connect Discovery 1.0 asks a provider to publish its endpoints as JSON
 * at =<issuer>/.well-known/openid-configuration=. ORE reads it once per provider
 * and keeps it, so no endpoint is written into the code.
 */
struct ORES_HTTP_API_EXPORT provider_metadata final {
    /// The identifier the provider stamps on its tokens as =iss=.
    std::string issuer;

    /// Where the browser is sent to approve the sign-in.
    std::string authorization_endpoint;

    /// Where the authorization code is exchanged for tokens.
    std::string token_endpoint;

    /// Where the keys the provider signs with are published.
    std::string jwks_uri;
};

/**
 * @brief Reads the discovery document, or says what is missing from it.
 */
[[nodiscard]] ORES_HTTP_API_EXPORT std::expected<provider_metadata, std::string>
parse_discovery(std::string_view json);

/**
 * @brief One sign-in's request to the provider, and the secrets that close it.
 *
 * The gateway keeps this while the browser is away, keyed by =state=, and
 * compares the =nonce= the provider echoes back. The verifier never leaves the
 * gateway except to the provider's token endpoint.
 */
struct ORES_HTTP_API_EXPORT authorization_request final {
    /// The address the browser is sent to.
    std::string url;

    /// The value the provider returns unchanged, so the answer can be matched.
    std::string state;

    /// The value the ID token must carry, so a replayed token is refused.
    std::string nonce;

    /// The RFC 7636 secret the token exchange must present.
    std::string code_verifier;
};

/**
 * @brief Builds a sign-in request: state, nonce, PKCE, and the address.
 *
 * @p scopes is space separated and must contain =openid=.
 */
[[nodiscard]] ORES_HTTP_API_EXPORT authorization_request
begin_authorization(const provider_metadata& metadata,
                    std::string_view client_id,
                    std::string_view redirect_uri,
                    std::string_view scopes);

/**
 * @brief The form body the token endpoint is posted.
 *
 * =application/x-www-form-urlencoded=, with the client's secret, so it never
 * travels in a query string or a log.
 */
[[nodiscard]] ORES_HTTP_API_EXPORT std::string token_request_body(std::string_view code,
                                                                  std::string_view redirect_uri,
                                                                  std::string_view client_id,
                                                                  std::string_view client_secret,
                                                                  std::string_view code_verifier);

/**
 * @brief Reads the ID token out of a token endpoint's answer.
 *
 * Returns what the provider said when the answer carries none, which is what a
 * refusal looks like.
 */
[[nodiscard]] ORES_HTTP_API_EXPORT std::expected<std::string, std::string>
id_token_of(std::string_view token_response_json);

/**
 * @brief =application/x-www-form-urlencoded= value escaping, as RFC 6749 asks.
 */
[[nodiscard]] ORES_HTTP_API_EXPORT std::string form_encode(std::string_view value);

/**
 * @brief A value nobody can guess: 32 random bytes, base64url encoded.
 *
 * Empty when the random source fails, which a caller must treat as a refusal.
 */
[[nodiscard]] ORES_HTTP_API_EXPORT std::string random_token();

}

#endif
