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
#ifndef ORES_HTTP_API_OIDC_PKCE_HPP
#define ORES_HTTP_API_OIDC_PKCE_HPP

#include "ores.http.api/export.hpp"
#include <string>
#include <string_view>

namespace ores::http::oidc {

/**
 * @brief The pair RFC 7636 calls the code verifier and its challenge.
 */
struct ORES_HTTP_API_EXPORT pkce_pair final {
    /// The secret the browser's flow keeps and sends only to the token endpoint.
    std::string verifier;

    /// =BASE64URL(SHA256(ASCII(verifier)))=, sent in the authorization request.
    std::string challenge;
};

/**
 * @brief Makes a code verifier from the system's random source, and its S256 challenge.
 *
 * 32 random bytes, base64url encoded, which is the 43 character verifier RFC
 * 7636 asks for: no padding, and no character outside the unreserved set.
 */
[[nodiscard]] ORES_HTTP_API_EXPORT pkce_pair make_pkce();

/**
 * @brief The S256 challenge of @p verifier, so a test can check a known answer.
 */
[[nodiscard]] ORES_HTTP_API_EXPORT std::string challenge_of(std::string_view verifier);

/**
 * @brief Whether @p verifier is the shape RFC 7636 allows.
 */
[[nodiscard]] ORES_HTTP_API_EXPORT bool is_valid_verifier(std::string_view verifier);

}

#endif
