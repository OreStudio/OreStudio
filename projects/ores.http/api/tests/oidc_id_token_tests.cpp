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
#include "oidc_test_keys.hpp"
#include "ores.http.api/oidc/id_token.hpp"
#include "ores.http.api/oidc/jwks.hpp"
#include "ores.logging/logger.hpp"
#include "test_suite.hpp"
#include <catch2/catch_test_macros.hpp>

namespace {

using namespace ores::http::oidc;
using namespace ores::logging;

const std::string issuer = "https://accounts.google.com";
const std::string audience = "ores-client.apps.googleusercontent.com";

/// The key set a provider publishes, and the token it signs with the private half.
struct signed_token final {
    ores::http::api::tests::test_key_pair keys;
    std::string token;
};

signed_token a_signed_token(std::string nonce = "nonce-1") {
    auto keys = ores::http::api::tests::make_key_pair("the-signing-key");
    return signed_token{.keys = keys,
                        .token = ores::http::api::tests::sign_id_token(
                            keys, issuer, audience, "subject-1", std::move(nonce))};
}

}

TEST_CASE("a_signed_id_token_states_the_person_the_address_and_its_verification",
          "[oidc][id-token]") {
    auto lg(make_logger(test_suite));
    ORES_LOG_SEV(lg, info) << "Testing what a provider's ID token says once it verifies";

    const auto signed_by_provider = a_signed_token();
    const auto kid = kid_of_token(signed_by_provider.token).value();
    const auto pem = pem_for_kid(signed_by_provider.keys.jwks_json, kid).value();

    const auto claims = validate(signed_by_provider.token, pem, issuer, audience, "nonce-1");

    REQUIRE(claims.has_value());
    REQUIRE(claims->subject == "subject-1");
    REQUIRE(claims->issuer == issuer);
    REQUIRE(claims->audience == audience);
    REQUIRE(claims->email == "person@example.com");
    REQUIRE(claims->email_verified);
    REQUIRE(claims->nonce == "nonce-1");
    REQUIRE(claims->name == "A Person");
}

TEST_CASE("an_id_token_that_answers_another_sign_in_is_refused", "[oidc][id-token]") {
    auto lg(make_logger(test_suite));
    ORES_LOG_SEV(lg, info) << "Testing that a token cannot be replayed into another sign-in";

    const auto signed_by_provider = a_signed_token();

    const auto claims = validate(
        signed_by_provider.token, signed_by_provider.keys.public_pem, issuer, audience, "another");

    REQUIRE_FALSE(claims.has_value());
    REQUIRE(claims.error().find("another sign-in") != std::string::npos);
}

TEST_CASE("an_id_token_signed_by_another_key_is_refused", "[oidc][id-token]") {
    auto lg(make_logger(test_suite));
    ORES_LOG_SEV(lg, info) << "Testing that only the provider's published key verifies its token";

    const auto signed_by_provider = a_signed_token();
    const auto other = ores::http::api::tests::make_key_pair("other-key");

    const auto claims =
        validate(signed_by_provider.token, other.public_pem, issuer, audience, "nonce-1");

    REQUIRE_FALSE(claims.has_value());
    REQUIRE(claims.error().find("not signed by the key") != std::string::npos);
}

TEST_CASE("an_id_token_minted_for_another_client_is_refused", "[oidc][id-token]") {
    auto lg(make_logger(test_suite));
    ORES_LOG_SEV(lg, info) << "Testing that a token another client asked for is refused";

    const auto signed_by_provider = a_signed_token();

    const auto claims = validate(signed_by_provider.token,
                                 signed_by_provider.keys.public_pem,
                                 issuer,
                                 "another-client",
                                 "nonce-1");

    REQUIRE_FALSE(claims.has_value());
    REQUIRE(claims.error().find("another client") != std::string::npos);
}

TEST_CASE("an_id_token_minted_by_another_issuer_is_refused", "[oidc][id-token]") {
    auto lg(make_logger(test_suite));
    ORES_LOG_SEV(lg, info) << "Testing that a token from another provider is refused";

    const auto signed_by_provider = a_signed_token();

    const auto claims = validate(signed_by_provider.token,
                                 signed_by_provider.keys.public_pem,
                                 "https://example.com",
                                 audience,
                                 "nonce-1");

    REQUIRE_FALSE(claims.has_value());
    REQUIRE(claims.error().find("another issuer") != std::string::npos);
}

TEST_CASE("an_expired_id_token_is_refused_however_valid_its_signature", "[oidc][id-token]") {
    auto lg(make_logger(test_suite));
    ORES_LOG_SEV(lg, info) << "Testing that expiry is a rule of its own";

    const auto keys = ores::http::api::tests::make_key_pair();
    const auto token = ores::http::api::tests::sign_id_token(keys,
                                                             issuer,
                                                             audience,
                                                             "subject-1",
                                                             "nonce-1",
                                                             "person@example.com",
                                                             true,
                                                             std::chrono::seconds(-60));

    const auto claims = validate(token, keys.public_pem, issuer, audience, "nonce-1");

    REQUIRE_FALSE(claims.has_value());
    REQUIRE(claims.error().find("expired") != std::string::npos);
}

TEST_CASE("an_unverified_address_passes_the_signature_and_is_reported", "[oidc][id-token]") {
    auto lg(make_logger(test_suite));
    ORES_LOG_SEV(lg, info) << "Testing that the address's verification is reported, not enforced";

    const auto keys = ores::http::api::tests::make_key_pair();
    const auto token = ores::http::api::tests::sign_id_token(
        keys, issuer, audience, "subject-1", "nonce-1", "person@example.com", false);

    const auto claims = validate(token, keys.public_pem, issuer, audience, "nonce-1");

    REQUIRE(claims.has_value());
    REQUIRE_FALSE(claims->email_verified);
}

TEST_CASE("text_that_is_not_a_token_is_refused", "[oidc][id-token]") {
    auto lg(make_logger(test_suite));
    ORES_LOG_SEV(lg, info) << "Testing that no key means no verification";

    const auto keys = ores::http::api::tests::make_key_pair();

    REQUIRE_FALSE(validate("header.payload.signature", "", issuer, audience, "n").has_value());
    REQUIRE_FALSE(
        validate("header.payload.signature", keys.public_pem, issuer, audience, "n").has_value());
}

TEST_CASE("claims_are_read_from_the_payload_alone", "[oidc][id-token]") {
    auto lg(make_logger(test_suite));
    ORES_LOG_SEV(lg, info) << "Testing the read that trusts nothing";

    const auto signed_by_provider = a_signed_token();
    const auto claims = read_claims(signed_by_provider.token);

    REQUIRE(claims.has_value());
    REQUIRE(claims->subject == "subject-1");
    REQUIRE(claims->nonce == "nonce-1");
}

TEST_CASE("unreadable_text_states_no_claims", "[oidc][id-token]") {
    auto lg(make_logger(test_suite));
    ORES_LOG_SEV(lg, info) << "Testing that text which is not a token is refused, not half read";

    REQUIRE_FALSE(read_claims("nonsense").has_value());
    REQUIRE_FALSE(read_claims("a.b.c").has_value());
}
