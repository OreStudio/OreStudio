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
#ifndef ORES_HTTP_API_OIDC_ID_TOKEN_HPP
#define ORES_HTTP_API_OIDC_ID_TOKEN_HPP

#include "ores.http.api/export.hpp"
#include <expected>
#include <string>
#include <string_view>

namespace ores::http::oidc {

/**
 * @brief What a provider's ID token says about the person who signed in.
 *
 * Only the members ORE acts on are read: the subject that names the person at
 * the provider, the issuer and audience the token is bound to, the address and
 * whether the provider verified it, the nonce this sign-in chose, and the name
 * to greet the person by.
 */
struct ORES_HTTP_API_EXPORT id_token_claims final {
    /// =sub=, the provider's own identifier for the person.
    std::string subject;

    /// =iss=.
    std::string issuer;

    /// =aud=, the client the token was minted for; an array's first answer is taken.
    std::string audience;

    /// =email=, absent for a provider that publishes no address.
    std::string email;

    /// =email_verified=.
    bool email_verified = false;

    /// =nonce=, the value the sign-in chose.
    std::string nonce;

    /// =name=, shown to the person, and never used to identify them.
    std::string name;

    /// =picture=, the address of the person's picture, when the provider states one.
    std::string picture;

    /// =azp=, the party the token was authorized for, when the provider says it.
    std::string authorized_party;
};

/**
 * @brief Reads a token's claims without checking its signature.
 *
 * For a token already verified, and for a test. Nothing decides anything on
 * these claims alone, because anybody can write a token nobody signed.
 */
[[nodiscard]] ORES_HTTP_API_EXPORT std::expected<id_token_claims, std::string>
read_claims(std::string_view token);

/**
 * @brief Validates an ID token, and answers what it says.
 *
 * The signature is checked against @p public_key_pem, and the token is refused
 * unless its issuer is @p issuer, its audience @p audience, its nonce @p nonce,
 * and it has not expired. Expiry, issuer and audience are the verifier's;
 * the nonce is compared here, since it binds the token to this sign-in.
 */
[[nodiscard]] ORES_HTTP_API_EXPORT std::expected<id_token_claims, std::string>
validate(std::string_view token,
         std::string_view public_key_pem,
         std::string_view issuer,
         std::string_view audience,
         std::string_view nonce);

}

#endif
