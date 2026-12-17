/* -*- mode: c++; tab-width: 4; indent-tabs-mode: nil; c-basic-offset: 4 -*-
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
#include "ores.http.api/oauth/client_document.hpp"
#include <catch2/catch_test_macros.hpp>
#include <string>

namespace {

using namespace ores::http;

/*
 * The names in this file are prefixed because the component's test files share
 * one translation unit.
 */
const std::string client_document_id = "https://client.example/oauth/metadata.json";

std::string client_document_with(const std::string& members) {
    return R"({"client_id":")" + client_document_id + R"(","client_name":"Example",)" + members +
           "}";
}

const std::string client_document_redirects =
    R"("redirect_uris":["https://client.example/callback","http://127.0.0.1:3000/callback"])";

}

TEST_CASE("a_client_identifier_is_an_https_address_of_a_document", "[oauth][client]") {
    CHECK_FALSE(oauth::client_identifier_refusal(client_document_id).has_value());

    for (const auto* refused : {"client-1",
                                "http://client.example/metadata.json",
                                "https://client.example",
                                "https://client.example/",
                                "https://user@client.example/metadata.json",
                                "https://client.example/metadata.json#part",
                                "https://client.example/a/../metadata.json",
                                "https:///metadata.json"}) {
        INFO(refused);
        CHECK(oauth::client_identifier_refusal(refused).has_value());
    }
}

TEST_CASE("a_client_document_is_read_into_what_a_person_is_shown", "[oauth][client]") {
    const auto read = oauth::parse_client_document(
        client_document_id,
        client_document_with(
            client_document_redirects +
            R"(,"client_uri":"https://client.example","token_endpoint_auth_method":"none")"));

    REQUIRE(read.has_value());
    CHECK(read->id == client_document_id);
    CHECK(read->name == "Example");
    CHECK(read->uri == "https://client.example");
    CHECK(read->redirect_uris.size() == 2);
}

TEST_CASE("a_client_document_that_breaks_a_rule_is_refused", "[oauth][client]") {
    const auto refused = [](const std::string& text) {
        return !oauth::parse_client_document(client_document_id, text).has_value();
    };

    CHECK(refused("not json"));
    CHECK(refused("[]"));
    CHECK(refused(R"({"client_id":"https://other.example/metadata.json","client_name":"Example",)" +
                  client_document_redirects + "}"));
    CHECK(refused(R"({"client_id":")" + client_document_id + R"(",)" + client_document_redirects +
                  "}"));
    CHECK(refused(client_document_with(R"("redirect_uris":[])")));
    CHECK(refused(client_document_with(R"("redirect_uris":["http://client.example/callback"])")));
    CHECK(refused(client_document_with(R"("redirect_uris":["custom:/callback"])")));
    CHECK(refused(client_document_with(R"("redirect_uris":["https://user@client.example/cb"])")));
    CHECK(refused(client_document_with(client_document_redirects +
                                       R"(,"client_uri":"http://client.example")")));
    CHECK(refused(client_document_with(client_document_redirects + R"(,"client_secret":"s")")));
    CHECK(refused(client_document_with(client_document_redirects +
                                       R"(,"token_endpoint_auth_method":"private_key_jwt")")));
}

TEST_CASE("a_code_goes_only_to_an_address_the_document_states", "[oauth][client]") {
    const auto known = oauth::parse_client_document(
        client_document_id, client_document_with(client_document_redirects));
    REQUIRE(known.has_value());

    CHECK(oauth::allows_redirect(*known, "https://client.example/callback"));
    CHECK(oauth::allows_redirect(*known, "http://127.0.0.1:3000/callback"));
    CHECK(oauth::allows_redirect(*known, "http://127.0.0.1:49152/callback"));

    CHECK_FALSE(oauth::allows_redirect(*known, "https://client.example/callback/other"));
    CHECK_FALSE(oauth::allows_redirect(*known, "https://client.example:8443/callback"));
    CHECK_FALSE(oauth::allows_redirect(*known, "http://127.0.0.1:3000/other"));
    CHECK_FALSE(oauth::allows_redirect(*known, "http://localhost:3000/callback"));
    CHECK_FALSE(oauth::allows_redirect(*known, "https://attacker.example/callback"));
}

TEST_CASE("an_ipv6_loopback_address_matches_whatever_its_port", "[oauth][client]") {
    const auto known = oauth::parse_client_document(
        client_document_id, client_document_with(R"("redirect_uris":["http://[::1]:3000/cb"])"));
    REQUIRE(known.has_value());

    CHECK(oauth::allows_redirect(*known, "http://[::1]:49152/cb"));
    CHECK_FALSE(oauth::allows_redirect(*known, "http://127.0.0.1:3000/cb"));
}
