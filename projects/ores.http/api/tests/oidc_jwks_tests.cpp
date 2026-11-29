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
#include "ores.logging/logger.hpp"
#include "test_suite.hpp"
#include <catch2/catch_test_macros.hpp>

namespace {

using namespace ores::http::oidc;
using namespace ores::logging;

}

TEST_CASE("the_key_a_provider_publishes_comes_back_as_pem", "[oidc][jwks]") {
    auto lg(make_logger(test_suite));
    ORES_LOG_SEV(lg, info) << "Testing that a published key set becomes a key a token is checked "
                              "with";

    const auto keys = ores::http::api::tests::make_key_pair("the-signing-key");

    const auto pem = pem_for_kid(keys.jwks_json, "the-signing-key");

    REQUIRE(pem.has_value());
    REQUIRE(pem->find("BEGIN PUBLIC KEY") != std::string::npos);
}

TEST_CASE("a_key_set_never_answers_a_key_it_does_not_publish", "[oidc][jwks]") {
    auto lg(make_logger(test_suite));
    ORES_LOG_SEV(lg, info) << "Testing that a kid the provider never published is refused, even "
                              "when the set holds one key";

    const auto keys = ores::http::api::tests::make_key_pair("the-signing-key");

    REQUIRE_FALSE(pem_for_kid(keys.jwks_json, "another-key").has_value());
}

TEST_CASE("the_key_a_token_names_is_the_one_returned", "[oidc][jwks]") {
    auto lg(make_logger(test_suite));
    ORES_LOG_SEV(lg, info) << "Testing that a set of two keys answers each of them, and never a "
                              "guess";

    const auto first = ores::http::api::tests::make_key_pair("first");
    const auto second = ores::http::api::tests::make_key_pair("second");
    const auto both = ores::http::api::tests::jwks_json_of({first, second});

    const auto first_pem = pem_for_kid(both, "first");
    const auto second_pem = pem_for_kid(both, "second");

    REQUIRE(first_pem.has_value());
    REQUIRE(second_pem.has_value());
    REQUIRE(*first_pem != *second_pem);
    REQUIRE_FALSE(pem_for_kid(both, "unknown").has_value());
}

TEST_CASE("a_key_set_of_another_kind_is_refused", "[oidc][jwks]") {
    auto lg(make_logger(test_suite));
    ORES_LOG_SEV(lg, info) << "Testing that a symmetric key is not read as RSA";

    const std::string symmetric = R"({"keys":[{"kty":"oct","kid":"k","k":"c2VjcmV0"}]})";

    REQUIRE_FALSE(read_key_set(symmetric).has_value());
}

TEST_CASE("text_that_is_not_a_key_set_is_refused", "[oidc][jwks]") {
    auto lg(make_logger(test_suite));
    ORES_LOG_SEV(lg, info) << "Testing that a document which is not a key set states no key";

    REQUIRE_FALSE(read_key_set("nonsense").has_value());
}

TEST_CASE("an_id_token_header_names_the_key_that_signed_it", "[oidc][jwks]") {
    auto lg(make_logger(test_suite));
    ORES_LOG_SEV(lg, info) << "Testing that the header is where the key's name is read";

    const auto keys = ores::http::api::tests::make_key_pair("the-signing-key");
    const auto token = ores::http::api::tests::sign_id_token(
        keys, "https://accounts.google.com", "ores-client", "subject-1", "nonce-1");

    const auto kid = kid_of_token(token);

    REQUIRE(kid.has_value());
    REQUIRE(*kid == "the-signing-key");
}

TEST_CASE("a_token_whose_header_names_no_key_is_refused", "[oidc][jwks]") {
    auto lg(make_logger(test_suite));
    ORES_LOG_SEV(lg, info) << "Testing that text which is not a token states no key";

    REQUIRE_FALSE(kid_of_token("not-a-token").has_value());
}
