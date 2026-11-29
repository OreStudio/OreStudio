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
#include "ores.http.api/oidc/pkce.hpp"
#include "ores.http.api/oidc/provider_metadata.hpp"
#include "test_suite.hpp"
#include <boost/url.hpp>
#include <catch2/catch_test_macros.hpp>

namespace {

using namespace ores::http::oidc;

const std::string google_discovery = R"({
  "issuer": "https://accounts.google.com",
  "authorization_endpoint": "https://accounts.google.com/o/oauth2/v2/auth",
  "token_endpoint": "https://oauth2.googleapis.com/token",
  "jwks_uri": "https://www.googleapis.com/oauth2/v3/certs",
  "response_types_supported": ["code"],
  "subject_types_supported": ["public"],
  "id_token_signing_alg_values_supported": ["RS256"]
})";

std::string parameter_of(const std::string& url, std::string_view name) {
    auto parsed = boost::urls::parse_uri(url).value();
    for (const auto& param : parsed.params())
        if (param.key == name)
            return std::string(param.value);
    return {};
}

}

SCENARIO("A provider's discovery document names where a sign-in goes", "[oidc][discovery]") {
    GIVEN("the document Google publishes") {
        const auto metadata = parse_discovery(google_discovery);

        THEN("the endpoints a sign-in needs are read") {
            REQUIRE(metadata.has_value());
            REQUIRE(metadata->issuer == "https://accounts.google.com");
            REQUIRE(metadata->authorization_endpoint ==
                    "https://accounts.google.com/o/oauth2/v2/auth");
            REQUIRE(metadata->token_endpoint == "https://oauth2.googleapis.com/token");
            REQUIRE(metadata->jwks_uri == "https://www.googleapis.com/oauth2/v3/certs");
        }
    }

    GIVEN("a document that names no key set") {
        auto broken = google_discovery;
        const auto start = broken.find("\"jwks_uri\"");
        const auto end = broken.find(',', start);
        broken.erase(start, end - start + 1);

        THEN("it is refused, naming what is missing") {
            const auto metadata = parse_discovery(broken);
            REQUIRE_FALSE(metadata.has_value());
            REQUIRE(metadata.error().find("key set") != std::string::npos);
        }
    }

    GIVEN("a document that is not JSON") {
        THEN("it is refused rather than half read") {
            REQUIRE_FALSE(parse_discovery("<html>").has_value());
        }
    }
}

SCENARIO("A sign-in request carries state, a nonce and a PKCE challenge", "[oidc][authorization]") {
    GIVEN("the metadata of a provider") {
        const auto metadata = parse_discovery(google_discovery).value();

        WHEN("a sign-in begins") {
            const auto request =
                begin_authorization(metadata,
                                    "ores-client",
                                    "http://localhost:20401/api/auth/google/callback",
                                    "openid email profile");

            THEN("it asks for a code, and names the client and where to come back to") {
                REQUIRE(parameter_of(request.url, "response_type") == "code");
                REQUIRE(parameter_of(request.url, "client_id") == "ores-client");
                REQUIRE(parameter_of(request.url, "redirect_uri") ==
                        "http://localhost:20401/api/auth/google/callback");
                REQUIRE(parameter_of(request.url, "scope") == "openid email profile");
            }

            AND_THEN("it carries the state and nonce it keeps, and a challenge, not the verifier") {
                REQUIRE(parameter_of(request.url, "state") == request.state);
                REQUIRE(parameter_of(request.url, "nonce") == request.nonce);
                REQUIRE(parameter_of(request.url, "code_challenge") ==
                        challenge_of(request.code_verifier));
                REQUIRE(request.url.find(request.code_verifier) == std::string::npos);
                REQUIRE(parameter_of(request.url, "code_challenge_method") == "S256");
            }

            AND_THEN("the state is long enough not to be guessed") {
                REQUIRE(request.state.size() >= 32);
                REQUIRE(request.nonce.size() >= 32);
                REQUIRE(is_valid_verifier(request.code_verifier));
            }
        }
    }
}

SCENARIO("The token exchange presents the code and the verifier", "[oidc][token]") {
    GIVEN("a code and the client it belongs to") {
        const auto body = token_request_body("a-code",
                                             "http://localhost:20401/api/auth/google/callback",
                                             "ores-client",
                                             "a-secret",
                                             "a-verifier");

        THEN("the body is the form the token endpoint reads") {
            REQUIRE(body.find("grant_type=authorization_code") != std::string::npos);
            REQUIRE(body.find("code=a-code") != std::string::npos);
            REQUIRE(body.find("client_secret=a-secret") != std::string::npos);
            REQUIRE(body.find("code_verifier=a-verifier") != std::string::npos);
        }
    }

    GIVEN("a value holding characters a form body would break") {
        THEN("they are escaped") {
            REQUIRE(form_encode("a b&c=d/e") == "a%20b%26c%3Dd%2Fe");
        }
    }
}

SCENARIO("The token endpoint's answer is read for its ID token", "[oidc][token]") {
    GIVEN("an answer carrying a token") {
        THEN("the token is what comes back") {
            const auto token = id_token_of(R"({"access_token":"a","id_token":"the-token"})");
            REQUIRE(token.has_value());
            REQUIRE(*token == "the-token");
        }
    }

    GIVEN("a refusal") {
        THEN("the provider's own words come back, so the screen can show them") {
            const auto token =
                id_token_of(R"({"error":"invalid_grant","error_description":"Bad code"})");
            REQUIRE_FALSE(token.has_value());
            REQUIRE(token.error() == "Bad code");
        }
    }

    GIVEN("an answer with neither") {
        THEN("it is refused") {
            REQUIRE_FALSE(id_token_of(R"({"access_token":"a"})").has_value());
        }
    }
}
