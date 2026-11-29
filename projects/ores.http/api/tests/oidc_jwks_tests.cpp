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
#include "ores.http.api/oidc/jwks.hpp"
#include "test_suite.hpp"
#include <catch2/catch_test_macros.hpp>

namespace {

using namespace ores::http::oidc;

}

SCENARIO("A provider's published key set becomes a key a token is checked with", "[oidc][jwks]") {
    GIVEN("a key set with one RSA key, written the way a provider publishes one") {
        const auto keys = ores::http::api::tests::make_key_pair("the-signing-key");

        WHEN("the key it names is asked for") {
            const auto pem = pem_for_kid(keys.jwks_json, "the-signing-key");

            THEN("the key comes back as PEM") {
                REQUIRE(pem.has_value());
                REQUIRE(pem->find("BEGIN PUBLIC KEY") != std::string::npos);
            }
        }

        WHEN("another key is asked for, and the set holds only one") {
            const auto pem = pem_for_kid(keys.jwks_json, "another-key");

            THEN("the one key is that key, because a set of one needs no label twice") {
                REQUIRE(pem.has_value());
            }
        }
    }

    GIVEN("a key set of two RSA keys") {
        const auto first = ores::http::api::tests::make_key_pair("first");
        const auto second = ores::http::api::tests::make_key_pair("second");
        const auto both = ores::http::api::tests::jwks_json_of({first, second});

        THEN("the key the token names is the one returned, and never a guess") {
            const auto first_pem = pem_for_kid(both, "first");
            const auto second_pem = pem_for_kid(both, "second");
            REQUIRE(first_pem.has_value());
            REQUIRE(second_pem.has_value());
            REQUIRE(*first_pem != *second_pem);
            REQUIRE_FALSE(pem_for_kid(both, "unknown").has_value());
        }
    }

    GIVEN("a key set of another kind of key") {
        const std::string symmetric = R"({"keys":[{"kty":"oct","kid":"k","k":"c2VjcmV0"}]})";

        THEN("it is refused rather than read as RSA") {
            REQUIRE_FALSE(read_key_set(symmetric).has_value());
        }
    }

    GIVEN("a key set that is not JSON") {
        THEN("it is refused") {
            REQUIRE_FALSE(read_key_set("nonsense").has_value());
        }
    }
}

SCENARIO("An ID token's header names the key that signed it", "[oidc][jwks]") {
    GIVEN("a token a provider signed") {
        const auto keys = ores::http::api::tests::make_key_pair("the-signing-key");
        const auto token = ores::http::api::tests::sign_id_token(
            keys, "https://accounts.google.com", "ores-client", "subject-1", "nonce-1");

        THEN("the key is named by the header") {
            const auto kid = kid_of_token(token);
            REQUIRE(kid.has_value());
            REQUIRE(*kid == "the-signing-key");
        }
    }

    GIVEN("text that is not a token") {
        THEN("it is refused") {
            REQUIRE_FALSE(kid_of_token("not-a-token").has_value());
        }
    }
}
