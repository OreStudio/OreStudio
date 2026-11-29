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
#include "ores.logging/logger.hpp"
#include "test_suite.hpp"
#include <catch2/catch_test_macros.hpp>

namespace {

using namespace ores::http::oidc;
using namespace ores::logging;

}

TEST_CASE("base64url_writes_the_url_alphabet_without_padding", "[oidc][base64url]") {
    auto lg(make_logger(test_suite));
    ORES_LOG_SEV(lg, info) << "Testing the alphabet a URL and a token can both carry";

    const std::string bytes = "\xfb\xff\xbf";

    const auto encoded = base64url::encode(bytes);

    REQUIRE(encoded == "-_-_");
    REQUIRE(base64url::decode(encoded) == bytes);
}

TEST_CASE("base64url_decodes_the_payload_a_provider_wrote", "[oidc][base64url]") {
    auto lg(make_logger(test_suite));
    ORES_LOG_SEV(lg, info) << "Testing that a payload's encoding is not a whole byte string";

    const auto encoded = base64url::encode(std::string_view("{\"sub\":\"1\"}"));

    REQUIRE(base64url::decode(encoded) == "{\"sub\":\"1\"}");
}

TEST_CASE("base64url_refuses_text_that_is_not_base64url", "[oidc][base64url]") {
    auto lg(make_logger(test_suite));
    ORES_LOG_SEV(lg, info) << "Testing that a character outside the alphabet is refused, not "
                              "dropped";

    REQUIRE(base64url::decode("not base64url!").empty());
    REQUIRE(base64url::decode("a").empty());
}

TEST_CASE("pkce_challenge_is_the_one_the_standard_publishes", "[oidc][pkce]") {
    auto lg(make_logger(test_suite));
    ORES_LOG_SEV(lg, info) << "Testing the S256 challenge of the verifier RFC 7636 publishes";

    const std::string verifier = "dBjftJeZ4CVP-mB92K27uhbUJU1p1r_wW1gFWFOEjXk";

    REQUIRE(challenge_of(verifier) == "E9Melhoa2OwvFrEMTJguCHaoeK1t8URWbuGJSstw-cM");
    REQUIRE(is_valid_verifier(verifier));
}

TEST_CASE("a_pkce_pair_has_the_length_and_shape_the_standard_asks_for", "[oidc][pkce]") {
    auto lg(make_logger(test_suite));
    ORES_LOG_SEV(lg, info) << "Testing the verifier and challenge a sign-in mints";

    const auto pair = make_pkce();

    REQUIRE(pair.verifier.size() == 43);
    REQUIRE(is_valid_verifier(pair.verifier));
    REQUIRE(pair.challenge == challenge_of(pair.verifier));
    REQUIRE(pair.challenge != pair.verifier);
    REQUIRE(make_pkce().verifier != pair.verifier);
}

TEST_CASE("a_verifier_shorter_than_the_standard_allows_is_refused", "[oidc][pkce]") {
    auto lg(make_logger(test_suite));
    ORES_LOG_SEV(lg, info) << "Testing the shortest verifier the standard forbids";

    REQUIRE_FALSE(is_valid_verifier("short"));
}
