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
#include "ores.http.api/oauth/token_request.hpp"
#include "ores.http.api/oidc/pkce.hpp"
#include <boost/json.hpp>
#include <catch2/catch_test_macros.hpp>
#include <string>

namespace {

using namespace ores::http;

/*
 * The names in this file are prefixed because the component's test files share
 * one translation unit.
 */
const std::string token_verifier = "dBjftJeZ4CVP-mB92K27uhbUJU1p1r_wW1gFWFOEjXk";

oauth::authorization_request token_approved() {
    return oauth::authorization_request{.client_id = "https://client.example/metadata.json",
                                        .redirect_uri = "http://127.0.0.1:3000/cb",
                                        .state = "s",
                                        .code_challenge = oidc::challenge_of(token_verifier),
                                        .resource = "https://ores.example/mcp"};
}

oauth::token_parameters token_sound_exchange() {
    return oauth::token_parameters{.grant_type = "authorization_code",
                                   .code = "a-code",
                                   .redirect_uri = "http://127.0.0.1:3000/cb",
                                   .client_id = "https://client.example/metadata.json",
                                   .code_verifier = token_verifier,
                                   .resource = "https://ores.example/mcp",
                                   .refresh_token = {}};
}

std::string token_fault_code(const oauth::token_parameters& asked) {
    const auto fault = oauth::code_exchange_fault(asked, token_approved());
    return fault ? fault->code : std::string{};
}

}

TEST_CASE("a_token_form_is_read_with_its_values_decoded", "[oauth][token]") {
    const auto read = oauth::read_token_form(
        "grant_type=authorization_code&code=a+b%26c&redirect_uri=http%3A%2F%2F127.0.0.1%3A3000%2Fcb"
        "&client_id=https%3A%2F%2Fclient.example%2Fmetadata.json&code_verifier=v&unknown=1");

    REQUIRE(read.has_value());
    CHECK(read->grant_type == "authorization_code");
    CHECK(read->code == "a b&c");
    CHECK(read->redirect_uri == "http://127.0.0.1:3000/cb");
    CHECK(read->client_id == "https://client.example/metadata.json");
    CHECK(read->code_verifier == "v");
    CHECK(read->refresh_token.empty());
}

TEST_CASE("a_token_form_that_states_a_member_twice_is_refused", "[oauth][token]") {
    const auto twice =
        oauth::read_token_form("grant_type=refresh_token&refresh_token=a&refresh_token=b");
    REQUIRE_FALSE(twice.has_value());
    CHECK(twice.error().code == "invalid_request");

    CHECK_FALSE(oauth::read_token_form("%zz=1").has_value());
}

TEST_CASE("a_code_is_exchanged_by_the_client_it_was_given_to", "[oauth][token]") {
    CHECK(token_fault_code(token_sound_exchange()).empty());

    auto resource_left_out = token_sound_exchange();
    resource_left_out.resource.clear();
    CHECK(token_fault_code(resource_left_out).empty());

    auto other_client = token_sound_exchange();
    other_client.client_id = "https://other.example/metadata.json";
    CHECK(token_fault_code(other_client) == "invalid_grant");

    auto other_address = token_sound_exchange();
    other_address.redirect_uri = "http://127.0.0.1:3000/other";
    CHECK(token_fault_code(other_address) == "invalid_grant");

    auto other_resource = token_sound_exchange();
    other_resource.resource = "https://other.example/mcp";
    CHECK(token_fault_code(other_resource) == "invalid_target");
}

TEST_CASE("a_code_is_exchanged_only_for_the_verifier_of_its_challenge", "[oauth][token]") {
    auto wrong = token_sound_exchange();
    wrong.code_verifier = "another-verifier-another-verifier-another-ver";
    CHECK(token_fault_code(wrong) == "invalid_grant");

    auto absent = token_sound_exchange();
    absent.code_verifier.clear();
    CHECK(token_fault_code(absent) == "invalid_request");

    auto no_client = token_sound_exchange();
    no_client.client_id.clear();
    CHECK(token_fault_code(no_client) == "invalid_request");

    // The challenge itself is not its own verifier: a plain comparison would pass it.
    auto the_challenge = token_sound_exchange();
    the_challenge.code_verifier = token_approved().code_challenge;
    CHECK(token_fault_code(the_challenge) == "invalid_grant");
}

TEST_CASE("a_token_answer_and_a_refusal_are_the_bodies_the_protocol_states", "[oauth][token]") {
    const auto answer = boost::json::parse(oauth::token_answer("an-access-token", 300, "a-key"));
    CHECK(answer.at("access_token").as_string() == "an-access-token");
    CHECK(answer.at("token_type").as_string() == "Bearer");
    CHECK(answer.at("expires_in").as_int64() == 300);
    CHECK(answer.at("refresh_token").as_string() == "a-key");

    const auto refusal =
        boost::json::parse(oauth::token_refusal({"invalid_grant", "The code is not known."}));
    CHECK(refusal.at("error").as_string() == "invalid_grant");
    CHECK(refusal.at("error_description").as_string() == "The code is not known.");
}
