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
#include "ores.http.api/oauth/authorization_request.hpp"
#include <catch2/catch_test_macros.hpp>
#include <string>

namespace {

using namespace ores::http;

/*
 * The names in this file are prefixed because the component's test files share
 * one translation unit.
 */
const std::string authorization_resource = "https://ores.example/mcp";

oauth::authorization_parameters authorization_sound_parameters() {
    return oauth::authorization_parameters{
        .response_type = "code",
        .client_id = "https://client.example/oauth/metadata.json",
        .redirect_uri = "https://client.example/callback",
        .state = "client-state",
        .code_challenge = "E9Melhoa2OwvFrEMTJguCHaoeK1t8URWbuGJSstw-cM",
        .code_challenge_method = "S256",
        .resource = authorization_resource};
}

std::string authorization_fault_code(const oauth::authorization_parameters& asked) {
    const auto read = oauth::read_authorization_request(asked, authorization_resource);
    return read ? std::string{} : read.error().code;
}

}

TEST_CASE("a_sound_request_for_a_code_is_read_whole", "[oauth][authorize]") {
    const auto asked = authorization_sound_parameters();
    const auto read = oauth::read_authorization_request(asked, authorization_resource);

    REQUIRE(read.has_value());
    CHECK(read->client_id == asked.client_id);
    CHECK(read->redirect_uri == asked.redirect_uri);
    CHECK(read->state == "client-state");
    CHECK(read->code_challenge == asked.code_challenge);
    CHECK(read->resource == authorization_resource);
}

TEST_CASE("a_request_for_anything_but_a_code_is_refused", "[oauth][authorize]") {
    auto asked = authorization_sound_parameters();
    asked.response_type = "token";
    CHECK(authorization_fault_code(asked) == "unsupported_response_type");

    asked.response_type.clear();
    CHECK(authorization_fault_code(asked) == "unsupported_response_type");
}

TEST_CASE("a_request_without_an_s256_challenge_is_refused", "[oauth][authorize]") {
    auto plain = authorization_sound_parameters();
    plain.code_challenge_method = "plain";
    CHECK(authorization_fault_code(plain) == "invalid_request");

    auto unstated = authorization_sound_parameters();
    unstated.code_challenge_method.clear();
    CHECK(authorization_fault_code(unstated) == "invalid_request");

    auto absent = authorization_sound_parameters();
    absent.code_challenge.clear();
    CHECK(authorization_fault_code(absent) == "invalid_request");

    auto misshapen = authorization_sound_parameters();
    misshapen.code_challenge = "E9Melhoa2OwvFrEMTJguCHaoeK1t8URWbuGJSstw+cM";
    CHECK(authorization_fault_code(misshapen) == "invalid_request");
}

TEST_CASE("a_request_for_another_resource_is_refused", "[oauth][authorize]") {
    auto other = authorization_sound_parameters();
    other.resource = "https://other.example/mcp";
    CHECK(authorization_fault_code(other) == "invalid_target");

    auto unstated = authorization_sound_parameters();
    unstated.resource.clear();
    CHECK(authorization_fault_code(unstated) == "invalid_target");
}

TEST_CASE("an_answer_is_added_to_the_redirect_address_encoded", "[oauth][authorize]") {
    // A value is encoded as a form writes it: a space is a plus, and an
    // ampersand, which would end the member, is escaped.
    CHECK(oauth::redirect_with("https://client.example/callback",
                               {{"code", "a b&c"}, {"state", "s=1"}}) ==
          "https://client.example/callback?code=a+b%26c&state=s=1");
    CHECK(oauth::redirect_with("http://127.0.0.1:3000/cb?kept=1", {{"error", "access_denied"}}) ==
          "http://127.0.0.1:3000/cb?kept=1&error=access_denied");
    CHECK(
        oauth::redirect_with("https://client.example/callback", {{"code", "abc"}, {"state", ""}}) ==
        "https://client.example/callback?code=abc");
}

TEST_CASE("a_person_is_shown_the_host_a_code_goes_to", "[oauth][authorize]") {
    CHECK(oauth::redirect_authority("https://client.example/callback") == "client.example");
    CHECK(oauth::redirect_authority("http://127.0.0.1:3000/cb") == "127.0.0.1:3000");
    CHECK(oauth::redirect_authority("not an address").empty());
}

TEST_CASE("an_agent_is_named_from_the_clients_name_and_its_address", "[oauth][authorize]") {
    const std::string id = "https://client.example/oauth/metadata.json";
    const auto name = oauth::agent_name_of("Claude Desktop", id);

    REQUIRE(name.size() == std::string("Claude-Desktop-").size() + 8);
    CHECK(name.starts_with("Claude-Desktop-"));
    CHECK(oauth::agent_name_of("Claude Desktop", id) == name);
    CHECK(oauth::agent_name_of("  An  (odd) name! ", id).starts_with("An-odd-name-"));
    CHECK(oauth::agent_name_of("tool_1.2-beta", id).starts_with("tool_1.2-beta-"));
    CHECK(oauth::agent_name_of("!!!", id).starts_with("client-"));
    CHECK(oauth::agent_name_of(std::string(80, 'a'), id).size() == 64);
}

TEST_CASE("two_clients_of_one_name_are_two_agents", "[oauth][authorize]") {
    CHECK(oauth::agent_name_of("Claude Code", "https://client.example/metadata.json") !=
          oauth::agent_name_of("Claude Code", "https://other.example/metadata.json"));
}
