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
#include "ores.http/routes/iam/oauth_token_routes.hpp"
#include <boost/json.hpp>
#include <catch2/catch_test_macros.hpp>
#include <chrono>
#include <memory>
#include <string>
#include <vector>

namespace {

using namespace ores::http::routes::iam;
using namespace std::chrono_literals;
using ores::http::domain::http_request;
using ores::http::domain::http_response;
using ores::http::domain::http_status;

/*
 * The names in this file are prefixed because the component's test files share
 * one translation unit.
 */
const std::string token_route_verifier = "dBjftJeZ4CVP-mB92K27uhbUJU1p1r_wW1gFWFOEjXk";
const std::string token_route_client = "https%3A%2F%2Fclient.example%2Fmetadata.json";
const std::string token_route_redirect = "http%3A%2F%2F127.0.0.1%3A3000%2Fcb";

/// The token endpoint over an IAM that answers what a test tells it to.
struct token_route_fixture final {
    std::chrono::system_clock::time_point at{std::chrono::seconds(1'000'000)};
    std::vector<std::string> exchanged;
    std::vector<std::string> rotated;
    std::expected<oauth_access, oauth_key_failure> access{
        oauth_access{.token = "a-session-token", .expires_at = at + 300s}};
    std::expected<oauth_rotated, oauth_key_failure> next_key{oauth_rotated{
        .key = "the-second-key",
        .access = oauth_access{.token = "a-token-made-with-the-key", .expires_at = at + 300s}}};
    std::shared_ptr<oauth_authorizations> kept = std::make_shared<oauth_authorizations>();
    oauth_token_routes routes{kept,
                              [this](const std::string& key, const std::string&) {
                                  exchanged.push_back(key);
                                  return access;
                              },
                              [this](const std::string& key, const std::string&) {
                                  rotated.push_back(key);
                                  return next_key;
                              },
                              [this] {
                                  return at;
                              }};

    /// A code for an approval that holds the first key.
    std::string approved_code() {
        const auto code = kept->approve(oauth_approved{
            .request = {.client_id = "https://client.example/metadata.json",
                        .redirect_uri = "http://127.0.0.1:3000/cb",
                        .state = "s",
                        .code_challenge = ores::http::oidc::challenge_of(token_route_verifier),
                        .resource = "https://ores.example/mcp"},
            .key = "the-first-key"});
        REQUIRE(code.has_value());
        return *code;
    }

    http_response post(const std::string& form) {
        http_request req;
        req.method = ores::http::domain::http_method::post;
        req.body = form;
        req.remote_address = "203.0.113.7";
        return routes.token(req);
    }
};

std::string token_route_exchange(const std::string& code, const std::string& verifier) {
    return "grant_type=authorization_code&code=" + code + "&redirect_uri=" + token_route_redirect +
           "&client_id=" + token_route_client + "&code_verifier=" + verifier;
}

std::string token_route_error(const http_response& response) {
    return std::string(boost::json::parse(response.body).as_object().at("error").as_string());
}

}

TEST_CASE("a_code_is_exchanged_for_an_access_token_and_a_refresh_token", "[oauth][token]") {
    token_route_fixture fixture;
    const auto code = fixture.approved_code();

    const auto response = fixture.post(token_route_exchange(code, token_route_verifier));

    REQUIRE(response.status == http_status::ok);
    CHECK(response.headers.at("Cache-Control") == "no-store");
    const auto answer = boost::json::parse(response.body).as_object();
    CHECK(answer.at("access_token").as_string() == "a-session-token");
    CHECK(answer.at("token_type").as_string() == "Bearer");
    CHECK(answer.at("expires_in").as_int64() == 300);
    CHECK(answer.at("refresh_token").as_string() == "the-first-key");
    CHECK(fixture.exchanged == std::vector<std::string>{"the-first-key"});
}

TEST_CASE("a_code_is_exchanged_once", "[oauth][token]") {
    token_route_fixture fixture;
    const auto code = fixture.approved_code();
    REQUIRE(fixture.post(token_route_exchange(code, token_route_verifier)).status ==
            http_status::ok);

    const auto again = fixture.post(token_route_exchange(code, token_route_verifier));

    CHECK(again.status == http_status::bad_request);
    CHECK(token_route_error(again) == "invalid_grant");
    CHECK(fixture.exchanged.size() == 1);
}

TEST_CASE("a_wrong_verifier_spends_the_code_and_gets_no_token", "[oauth][token]") {
    token_route_fixture fixture;
    const auto code = fixture.approved_code();

    const auto wrong =
        fixture.post(token_route_exchange(code, "another-verifier-another-verifier-another-ver"));
    CHECK(wrong.status == http_status::bad_request);
    CHECK(token_route_error(wrong) == "invalid_grant");
    CHECK(wrong.headers.at("Cache-Control") == "no-store");

    CHECK(token_route_error(fixture.post(token_route_exchange(code, token_route_verifier))) ==
          "invalid_grant");
    CHECK(fixture.exchanged.empty());
}

TEST_CASE("a_refresh_token_is_replaced_at_every_use", "[oauth][token]") {
    token_route_fixture fixture;

    const auto response = fixture.post("grant_type=refresh_token&refresh_token=the-first-key");

    REQUIRE(response.status == http_status::ok);
    const auto answer = boost::json::parse(response.body).as_object();
    CHECK(answer.at("refresh_token").as_string() == "the-second-key");
    CHECK(answer.at("access_token").as_string() == "a-token-made-with-the-key");
    CHECK(fixture.rotated == std::vector<std::string>{"the-first-key"});
    // IAM made the token with the key, so no second request could fail.
    CHECK(fixture.exchanged.empty());
}

TEST_CASE("a_new_key_that_came_without_a_token_is_exchanged", "[oauth][token]") {
    token_route_fixture fixture;
    fixture.next_key = oauth_rotated{.key = "the-second-key", .access = std::nullopt};

    const auto response = fixture.post("grant_type=refresh_token&refresh_token=the-first-key");

    REQUIRE(response.status == http_status::ok);
    const auto answer = boost::json::parse(response.body).as_object();
    CHECK(answer.at("access_token").as_string() == "a-session-token");
    CHECK(answer.at("refresh_token").as_string() == "the-second-key");
    CHECK(fixture.exchanged == std::vector<std::string>{"the-second-key"});
}

TEST_CASE("a_refresh_token_iam_refuses_gets_no_token", "[oauth][token]") {
    token_route_fixture fixture;
    fixture.next_key = std::unexpected(oauth_key_failure::refused);

    const auto response = fixture.post("grant_type=refresh_token&refresh_token=a-spent-key");

    CHECK(response.status == http_status::bad_request);
    CHECK(token_route_error(response) == "invalid_grant");
    CHECK(fixture.exchanged.empty());

    CHECK(token_route_error(fixture.post("grant_type=refresh_token")) == "invalid_request");
}

TEST_CASE("an_iam_that_cannot_be_asked_is_not_a_refusal_of_the_grant", "[oauth][token]") {
    token_route_fixture fixture;
    fixture.next_key = std::unexpected(oauth_key_failure::unavailable);
    const auto rotation = fixture.post("grant_type=refresh_token&refresh_token=the-first-key");
    CHECK(rotation.status == http_status::service_unavailable);
    CHECK(token_route_error(rotation) == "temporarily_unavailable");

    fixture.access = std::unexpected(oauth_key_failure::unavailable);
    const auto exchange =
        fixture.post(token_route_exchange(fixture.approved_code(), token_route_verifier));
    CHECK(exchange.status == http_status::service_unavailable);
}

TEST_CASE("another_kind_of_grant_and_a_body_that_is_no_form_are_refused", "[oauth][token]") {
    token_route_fixture fixture;

    CHECK(token_route_error(fixture.post("grant_type=password&username=a&password=b")) ==
          "unsupported_grant_type");
    CHECK(token_route_error(fixture.post("")) == "unsupported_grant_type");
    CHECK(token_route_error(fixture.post("grant_type=a&grant_type=b")) == "invalid_request");
}
