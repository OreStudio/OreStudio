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
#include "test_suite.hpp"
#include <catch2/catch_test_macros.hpp>

namespace {

using namespace ores::http::oidc;

const std::string issuer = "https://accounts.google.com";
const std::string audience = "ores-client.apps.googleusercontent.com";

}

SCENARIO("A provider's ID token names the person and proves it signed the token",
         "[oidc][id-token]") {
    GIVEN("a provider's key, published as a key set, and a token it signed") {
        const auto keys = ores::http::api::tests::make_key_pair("the-signing-key");
        const auto kid = kid_of_token(ores::http::api::tests::sign_id_token(
                                          keys, issuer, audience, "subject-1", "nonce-1"))
                             .value();
        const auto pem = pem_for_kid(keys.jwks_json, kid).value();
        const auto token =
            ores::http::api::tests::sign_id_token(keys, issuer, audience, "subject-1", "nonce-1");

        WHEN("it is validated against the published key") {
            const auto claims = validate(token, pem, issuer, audience, "nonce-1");

            THEN("the person, the address and its verification are what it says") {
                REQUIRE(claims.has_value());
                REQUIRE(claims->subject == "subject-1");
                REQUIRE(claims->issuer == issuer);
                REQUIRE(claims->audience == audience);
                REQUIRE(claims->email == "person@example.com");
                REQUIRE(claims->email_verified);
                REQUIRE(claims->nonce == "nonce-1");
                REQUIRE(claims->name == "A Person");
            }
        }

        WHEN("the token answers another sign-in") {
            THEN("it is refused, because a token cannot be replayed into a new one") {
                const auto claims = validate(token, pem, issuer, audience, "another-nonce");
                REQUIRE_FALSE(claims.has_value());
                REQUIRE(claims.error().find("another sign-in") != std::string::npos);
            }
        }

        WHEN("it is validated against another provider's key") {
            const auto other = ores::http::api::tests::make_key_pair("other-key");

            THEN("the signature is refused") {
                REQUIRE_FALSE(
                    validate(token, other.public_pem, issuer, audience, "nonce-1").has_value());
            }
        }

        WHEN("it is validated for another client") {
            THEN("the audience is refused") {
                REQUIRE_FALSE(
                    validate(token, pem, issuer, "another-client", "nonce-1").has_value());
            }
        }

        WHEN("it is validated for another issuer") {
            THEN("the issuer is refused") {
                REQUIRE_FALSE(
                    validate(token, pem, "https://example.com", audience, "nonce-1").has_value());
            }
        }
    }

    GIVEN("a token whose signature covers nothing") {
        const auto keys = ores::http::api::tests::make_key_pair();

        THEN("a token with no key to check is refused") {
            REQUIRE_FALSE(
                validate("header.payload.signature", keys.public_pem, issuer, audience, "n")
                    .has_value());
        }
    }

    GIVEN("a token that expired") {
        const auto keys = ores::http::api::tests::make_key_pair();
        const auto token = ores::http::api::tests::sign_id_token(keys,
                                                                 issuer,
                                                                 audience,
                                                                 "subject-1",
                                                                 "nonce-1",
                                                                 "person@example.com",
                                                                 true,
                                                                 std::chrono::seconds(-60));

        THEN("it is refused, however valid its signature") {
            REQUIRE_FALSE(
                validate(token, keys.public_pem, issuer, audience, "nonce-1").has_value());
        }
    }

    GIVEN("a token the provider marked as an unverified address") {
        const auto keys = ores::http::api::tests::make_key_pair();
        const auto token = ores::http::api::tests::sign_id_token(
            keys, issuer, audience, "subject-1", "nonce-1", "person@example.com", false);

        WHEN("it is validated") {
            const auto claims = validate(token, keys.public_pem, issuer, audience, "nonce-1");

            THEN("it passes the signature, and the caller is told the address is unproven") {
                REQUIRE(claims.has_value());
                REQUIRE_FALSE(claims->email_verified);
            }
        }
    }
}

SCENARIO("Claims can be read without trusting them", "[oidc][id-token]") {
    GIVEN("a token a provider signed") {
        const auto keys = ores::http::api::tests::make_key_pair();
        const auto token =
            ores::http::api::tests::sign_id_token(keys, issuer, audience, "subject-1", "nonce-1");

        THEN("the claims are read from the payload alone") {
            const auto claims = read_claims(token);
            REQUIRE(claims.has_value());
            REQUIRE(claims->subject == "subject-1");
            REQUIRE(claims->nonce == "nonce-1");
        }
    }

    GIVEN("text that is not a token") {
        THEN("it is refused rather than half read") {
            REQUIRE_FALSE(read_claims("nonsense").has_value());
            REQUIRE_FALSE(read_claims("a.b.c").has_value());
        }
    }
}
