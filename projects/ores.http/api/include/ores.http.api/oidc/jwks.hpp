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
#ifndef ORES_HTTP_API_OIDC_JWKS_HPP
#define ORES_HTTP_API_OIDC_JWKS_HPP

#include "ores.http.api/export.hpp"
#include <expected>
#include <string>
#include <string_view>
#include <vector>

namespace ores::http::oidc {

/**
 * @brief One RSA key a provider publishes, as a public key file.
 */
struct ORES_HTTP_API_EXPORT published_key final {
    /// The =kid= an ID token's header names to choose this key.
    std::string kid;

    /// The key as PEM, in the form the token verifier takes.
    std::string pem;
};

/**
 * @brief Reads the RSA keys of a provider's published key set (RFC 7517).
 *
 * Only =kty= RSA is read, and only its =n= and =e= members, which is what an ID
 * token signed RS256 needs. A key of another type is skipped rather than
 * refused: a provider may publish more than one kind beside the signing keys.
 */
[[nodiscard]] ORES_HTTP_API_EXPORT std::expected<std::vector<published_key>, std::string>
read_key_set(std::string_view jwks_json);

/**
 * @brief The PEM of the key @p kid names, or what is missing.
 *
 * A set with exactly one RSA key and no matching =kid= is taken to mean that
 * key, because a provider that publishes one key need not label it the same way
 * twice. A set with several keys and no match is an error, never a guess.
 */
[[nodiscard]] ORES_HTTP_API_EXPORT std::expected<std::string, std::string>
pem_for_kid(std::string_view jwks_json, std::string_view kid);

/**
 * @brief The =kid= an ID token's header names, for choosing the key.
 */
[[nodiscard]] ORES_HTTP_API_EXPORT std::expected<std::string, std::string>
kid_of_token(std::string_view token);

}

#endif
