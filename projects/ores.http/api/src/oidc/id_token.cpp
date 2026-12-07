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
#include "ores.http.api/oidc/id_token.hpp"
#include "ores.http.api/oidc/base64url.hpp"
#include "ores.security/jwt/jwt_authenticator.hpp"
#include "ores.security/jwt/jwt_error.hpp"
#include <boost/json.hpp>

namespace ores::http::oidc {

namespace {

namespace json = boost::json;

std::string read_claim(const json::object& object, std::string_view name) {
    if (const auto* value = object.if_contains(name)) {
        if (value->is_string())
            return std::string(value->as_string());
        if (value->is_bool())
            return value->as_bool() ? "true" : "false";
    }
    return {};
}

std::string payload_of(std::string_view token) {
    const auto first = token.find('.');
    if (first == std::string_view::npos)
        return {};
    const auto second = token.find('.', first + 1);
    if (second == std::string_view::npos)
        return {};
    return base64url::decode(token.substr(first + 1, second - first - 1));
}

}

std::expected<id_token_claims, std::string> read_claims(std::string_view token) {
    const auto payload = payload_of(token);
    if (payload.empty())
        return std::unexpected("The token carries no payload.");
    boost::system::error_code error;
    const auto parsed = json::parse(payload, error);
    if (error || !parsed.is_object())
        return std::unexpected("The token's payload is not a JSON object.");
    const auto& object = parsed.as_object();

    id_token_claims claims;
    claims.subject = read_claim(object, "sub");
    claims.issuer = read_claim(object, "iss");
    claims.email = read_claim(object, "email");
    claims.nonce = read_claim(object, "nonce");
    claims.name = read_claim(object, "name");
    claims.picture = read_claim(object, "picture");
    claims.authorized_party = read_claim(object, "azp");

    if (const auto* verified = object.if_contains("email_verified")) {
        if (verified->is_bool())
            claims.email_verified = verified->as_bool();
        else if (verified->is_string())
            claims.email_verified = verified->as_string() == "true";
    }

    if (const auto* audience = object.if_contains("aud")) {
        if (audience->is_string())
            claims.audience = std::string(audience->as_string());
        else if (audience->is_array() && !audience->as_array().empty())
            if (audience->as_array().front().is_string())
                claims.audience = std::string(audience->as_array().front().as_string());
    }

    if (claims.subject.empty())
        return std::unexpected("The token names no subject.");
    return claims;
}

std::expected<id_token_claims, std::string> validate(std::string_view token,
                                                     std::string_view public_key_pem,
                                                     std::string_view issuer,
                                                     std::string_view audience,
                                                     std::string_view nonce) {
    if (public_key_pem.empty())
        return std::unexpected("The provider's key is missing.");

    const auto verifier = ores::security::jwt::jwt_authenticator::create_rs256_verifier(
        std::string(public_key_pem), std::string(issuer), std::string(audience));
    const auto verified = verifier.validate(std::string(token));
    if (!verified) {
        /*
         * Each rule answers its own sentence, because a screen shows which one
         * stopped the sign-in: a signature that does not match the key held, a
         * token past its expiry, and a token minted for someone else are three
         * different faults and not one refusal.
         */
        using ores::security::jwt::jwt_error;
        switch (verified.error()) {
            case jwt_error::invalid_signature:
                return std::unexpected(
                    "The token was not signed by the key the provider publishes for it.");
            case jwt_error::expired_token:
                return std::unexpected("The token has expired.");
            case jwt_error::invalid_issuer:
                return std::unexpected("The token was minted by another issuer.");
            case jwt_error::invalid_audience:
                return std::unexpected("The token was minted for another client.");
            case jwt_error::missing_claims:
                return std::unexpected("The token states no subject or audience.");
            case jwt_error::invalid_token:
                return std::unexpected("The token could not be read.");
        }
        return std::unexpected("The token is not valid.");
    }

    auto claims = read_claims(token);
    if (!claims)
        return claims;

    if (claims->issuer != issuer)
        return std::unexpected("The token was minted by another issuer.");
    if (claims->audience != audience)
        return std::unexpected("The token was minted for another client.");
    if (claims->nonce != nonce)
        return std::unexpected("The token answers another sign-in.");
    return claims;
}

}
