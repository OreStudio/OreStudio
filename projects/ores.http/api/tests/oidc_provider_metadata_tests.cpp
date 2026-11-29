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
#include "ores.logging/logger.hpp"
#include "test_suite.hpp"
#include <boost/url.hpp>
#include <catch2/catch_test_macros.hpp>

namespace {

using namespace ores::http::oidc;
using namespace ores::logging;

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

TEST_CASE("the_discovery_document_names_where_a_sign_in_goes", "[oidc][discovery]") {
    auto lg(make_logger(test_suite));
    ORES_LOG_SEV(lg, info) << "Testing the endpoints a sign-in reads from the document Google "
                              "publishes";

    const auto metadata = parse_discovery(google_discovery);

    REQUIRE(metadata.has_value());
    REQUIRE(metadata->issuer == "https://accounts.google.com");
    REQUIRE(metadata->authorization_endpoint == "https://accounts.google.com/o/oauth2/v2/auth");
    REQUIRE(metadata->token_endpoint == "https://oauth2.googleapis.com/token");
    REQUIRE(metadata->jwks_uri == "https://www.googleapis.com/oauth2/v3/certs");
}

TEST_CASE("a_discovery_document_that_names_no_key_set_is_refused", "[oidc][discovery]") {
    auto lg(make_logger(test_suite));
    ORES_LOG_SEV(lg, info) << "Testing that a document missing its key set says so";

    auto broken = google_discovery;
    const auto start = broken.find("\"jwks_uri\"");
    const auto end = broken.find(',', start);
    broken.erase(start, end - start + 1);

    const auto metadata = parse_discovery(broken);

    REQUIRE_FALSE(metadata.has_value());
    REQUIRE(metadata.error().find("key set") != std::string::npos);
}

TEST_CASE("text_that_is_not_a_discovery_document_is_refused", "[oidc][discovery]") {
    auto lg(make_logger(test_suite));
    ORES_LOG_SEV(lg, info) << "Testing that a page which is not the document is not half read";

    REQUIRE_FALSE(parse_discovery("<html>").has_value());
}

TEST_CASE("a_sign_in_request_names_the_client_and_where_to_come_back_to", "[oidc][authorization]") {
    auto lg(make_logger(test_suite));
    ORES_LOG_SEV(lg, info) << "Testing the request a browser is sent to a provider with";

    const auto metadata = parse_discovery(google_discovery).value();

    const auto request = begin_authorization(metadata,
                                             "ores-client",
                                             "http://localhost:20401/api/auth/google/callback",
                                             "openid email profile");

    REQUIRE(parameter_of(request.url, "response_type") == "code");
    REQUIRE(parameter_of(request.url, "client_id") == "ores-client");
    REQUIRE(parameter_of(request.url, "redirect_uri") ==
            "http://localhost:20401/api/auth/google/callback");
    REQUIRE(parameter_of(request.url, "scope") == "openid email profile");
}

TEST_CASE("a_sign_in_request_carries_state_and_a_nonce_and_never_the_verifier",
          "[oidc][authorization]") {
    auto lg(make_logger(test_suite));
    ORES_LOG_SEV(lg, info) << "Testing that the challenge travels and the verifier stays";

    const auto metadata = parse_discovery(google_discovery).value();

    const auto request = begin_authorization(metadata,
                                             "ores-client",
                                             "http://localhost:20401/api/auth/google/callback",
                                             "openid email profile");

    REQUIRE(parameter_of(request.url, "state") == request.state);
    REQUIRE(parameter_of(request.url, "nonce") == request.nonce);
    REQUIRE(parameter_of(request.url, "code_challenge") == challenge_of(request.code_verifier));
    REQUIRE(request.url.find(request.code_verifier) == std::string::npos);
    REQUIRE(parameter_of(request.url, "code_challenge_method") == "S256");
    REQUIRE(request.state.size() >= 32);
    REQUIRE(request.nonce.size() >= 32);
    REQUIRE(is_valid_verifier(request.code_verifier));
}

TEST_CASE("the_token_request_is_the_form_the_endpoint_reads", "[oidc][token]") {
    auto lg(make_logger(test_suite));
    ORES_LOG_SEV(lg, info) << "Testing the body a code is exchanged with";

    const auto body = token_request_body("a-code",
                                         "http://localhost:20401/api/auth/google/callback",
                                         "ores-client",
                                         "a-secret",
                                         "a-verifier");

    REQUIRE(body.find("grant_type=authorization_code") != std::string::npos);
    REQUIRE(body.find("code=a-code") != std::string::npos);
    REQUIRE(body.find("client_secret=a-secret") != std::string::npos);
    REQUIRE(body.find("code_verifier=a-verifier") != std::string::npos);
}

TEST_CASE("a_public_client_presents_no_secret_at_all", "[oidc][token]") {
    auto lg(make_logger(test_suite));
    ORES_LOG_SEV(lg, info) << "Testing that a provider issuing public clients is asked without a "
                              "secret";

    const auto body = token_request_body(
        "a-code", "http://localhost:20401/api/auth/test/callback", "ores-test-client", "", "a-v");

    REQUIRE(body.find("client_id=ores-test-client") != std::string::npos);
    REQUIRE(body.find("client_secret") == std::string::npos);
}

TEST_CASE("a_form_value_holding_characters_a_body_would_break_is_escaped", "[oidc][token]") {
    auto lg(make_logger(test_suite));
    ORES_LOG_SEV(lg, info) << "Testing the escaping of a form value";

    REQUIRE(form_encode("a b&c=d/e") == "a%20b%26c%3Dd%2Fe");
}

TEST_CASE("the_token_answer_is_read_for_its_id_token", "[oidc][token]") {
    auto lg(make_logger(test_suite));
    ORES_LOG_SEV(lg, info) << "Testing the field a sign-in goes on to validate";

    const auto token = id_token_of(R"({"access_token":"a","id_token":"the-token"})");

    REQUIRE(token.has_value());
    REQUIRE(*token == "the-token");
}

TEST_CASE("a_token_answer_that_refuses_carries_the_provider_s_own_words", "[oidc][token]") {
    auto lg(make_logger(test_suite));
    ORES_LOG_SEV(lg, info) << "Testing that a refusal is shown as the provider stated it";

    const auto token = id_token_of(R"({"error":"invalid_grant","error_description":"Bad code"})");

    REQUIRE_FALSE(token.has_value());
    REQUIRE(token.error() == "Bad code");
}

TEST_CASE("a_token_answer_with_no_id_token_is_refused", "[oidc][token]") {
    auto lg(make_logger(test_suite));
    ORES_LOG_SEV(lg, info) << "Testing that an answer with no token states none";

    REQUIRE_FALSE(id_token_of(R"({"access_token":"a"})").has_value());
}
