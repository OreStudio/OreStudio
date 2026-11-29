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
#include "ores.http.api/oidc/base64url.hpp"
#include "ores.http.api/oidc/pkce.hpp"
#include "test_suite.hpp"
#include <catch2/catch_test_macros.hpp>

namespace {

using namespace ores::http::oidc;

}

SCENARIO("Base64url carries a value without characters a URL would eat", "[oidc][base64url]") {
    GIVEN("a byte string whose standard base64 has a plus, a slash and padding") {
        const std::string bytes = "\xfb\xff\xbf";

        WHEN("it is encoded") {
            const auto encoded = base64url::encode(bytes);

            THEN("the alphabet is the url one and no padding is written") {
                REQUIRE(encoded == "-_-_");
            }

            AND_THEN("it decodes to the bytes it started from") {
                REQUIRE(base64url::decode(encoded) == bytes);
            }
        }
    }

    GIVEN("the encoding of a token's payload, which is never a whole byte string") {
        const auto encoded = base64url::encode(std::string_view("{\"sub\":\"1\"}"));

        THEN("it decodes to the text a provider wrote") {
            REQUIRE(base64url::decode(encoded) == "{\"sub\":\"1\"}");
        }
    }

    GIVEN("text that is not base64url") {
        THEN("decoding refuses it rather than dropping the character") {
            REQUIRE(base64url::decode("not base64url!").empty());
            REQUIRE(base64url::decode("a").empty());
        }
    }
}

SCENARIO("PKCE binds a code to the browser that asked for it", "[oidc][pkce]") {
    GIVEN("the verifier RFC 7636 publishes as its example") {
        const std::string verifier = "dBjftJeZ4CVP-mB92K27uhbUJU1p1r_wW1gFWFOEjXk";

        THEN("its S256 challenge is the one the RFC publishes") {
            REQUIRE(challenge_of(verifier) == "E9Melhoa2OwvFrEMTJguCHaoeK1t8URWbuGJSstw-cM");
        }

        AND_THEN("the verifier is one the RFC allows") {
            REQUIRE(is_valid_verifier(verifier));
        }
    }

    GIVEN("a verifier and a challenge made by the system") {
        const auto pair = make_pkce();

        THEN("the verifier is the length and shape the standard asks for") {
            REQUIRE(pair.verifier.size() == 43);
            REQUIRE(is_valid_verifier(pair.verifier));
        }

        AND_THEN("the challenge is the verifier's own hash") {
            REQUIRE(pair.challenge == challenge_of(pair.verifier));
            REQUIRE(pair.challenge != pair.verifier);
        }

        AND_THEN("a second pair shares nothing with the first") {
            REQUIRE(make_pkce().verifier != pair.verifier);
        }
    }

    GIVEN("a verifier shorter than the standard allows") {
        THEN("it is refused") {
            REQUIRE_FALSE(is_valid_verifier("short"));
        }
    }
}
