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
#include "ores.http.api/net/record_routes.hpp"
#include "ores.http/routes/iam/oauth_authorization_routes.hpp"
#include <boost/json.hpp>
#include <catch2/catch_test_macros.hpp>
#include <memory>
#include <string>
#include <vector>

namespace {

using namespace ores::http::routes::iam;
using ores::http::domain::http_request;
using ores::http::domain::http_response;
using ores::http::domain::http_status;

/*
 * The names in this file are prefixed because the component's test files share
 * one translation unit.
 */
const std::string consent_client_id = "https://client.example/oauth/metadata.json";
const std::string consent_redirect = "https://client.example/callback";

/// The routes over one known client, with the grants a test asked for.
struct consent_fixture final {
    struct asked_grant final {
        std::string agent_name;
        std::string role;
        int valid_days = 0;
    };

    std::vector<asked_grant> grants;
    oauth_grant_answer answer{.success = true, .message = {}, .key = "the-first-key"};
    std::shared_ptr<oauth_authorizations> kept = std::make_shared<oauth_authorizations>();
    oauth_authorization_routes routes{
        [](const std::string& id) -> std::expected<ores::http::oauth::client, std::string> {
            if (id != consent_client_id)
                return std::unexpected("The document could not be read.");
            return ores::http::oauth::client{.id = id,
                                             .name = "Example Client",
                                             .uri = "https://client.example",
                                             .redirect_uris = {consent_redirect}};
        },
        [this](const http_request&,
               const std::string& agent_name,
               const std::string& role,
               int valid_days) {
            grants.push_back({agent_name, role, valid_days});
            return answer;
        },
        kept};
};

http_request consent_authorize_request() {
    http_request req;
    req.headers["host"] = "ores.example";
    req.headers["x-forwarded-proto"] = "https";
    req.query_params = {{"response_type", "code"},
                        {"client_id", consent_client_id},
                        {"redirect_uri", consent_redirect},
                        {"state", "client-state"},
                        {"code_challenge", "E9Melhoa2OwvFrEMTJguCHaoeK1t8URWbuGJSstw-cM"},
                        {"code_challenge_method", "S256"},
                        {"resource", "https://ores.example/mcp"}};
    return req;
}

std::string consent_location(const http_response& response) {
    const auto found = response.headers.find("Location");
    return found == response.headers.end() ? std::string{} : found->second;
}

/// The identifier a sound request is kept under.
std::string consent_kept_request(consent_fixture& fixture) {
    const auto location = consent_location(fixture.routes.authorize(consent_authorize_request()));
    const std::string prefix = "/consent?request=";
    REQUIRE(location.starts_with(prefix));
    return location.substr(prefix.size());
}

http_request consent_signed_in(const std::string& id, std::string body = {}) {
    http_request req;
    req.authenticated_user = ores::security::jwt::jwt_claims{};
    req.authenticated_user->subject = "alice";
    req.path_params["id"] = id;
    req.body = std::move(body);
    return req;
}

std::string consent_redirect_of(const http_response& response) {
    return std::string(boost::json::parse(response.body).as_object().at("redirect").as_string());
}

}

TEST_CASE("a_request_from_an_unknown_client_is_refused_on_the_page", "[oauth][authorize]") {
    consent_fixture fixture;
    auto req = consent_authorize_request();
    req.query_params["client_id"] = "https://other.example/oauth/metadata.json";

    const auto response = fixture.routes.authorize(req);

    CHECK(response.status == http_status::found);
    CHECK(consent_location(response) == "/consent?refused=unknown-client");
}

TEST_CASE("a_request_for_an_address_the_client_does_not_state_is_refused_on_the_page",
          "[oauth][authorize]") {
    consent_fixture fixture;
    auto req = consent_authorize_request();
    req.query_params["redirect_uri"] = "https://attacker.example/callback";

    const auto response = fixture.routes.authorize(req);

    CHECK(consent_location(response) == "/consent?refused=redirect-not-stated");
}

TEST_CASE("a_fault_in_a_trusted_request_is_answered_at_the_client", "[oauth][authorize]") {
    consent_fixture fixture;
    auto req = consent_authorize_request();
    req.query_params["code_challenge_method"] = "plain";

    const auto location = consent_location(fixture.routes.authorize(req));

    CHECK(location.starts_with(consent_redirect + "?error=invalid_request&"));
    CHECK(location.ends_with("&state=client-state"));
}

TEST_CASE("a_sound_request_is_shown_to_a_person_who_is_signed_in", "[oauth][authorize]") {
    consent_fixture fixture;
    const auto id = consent_kept_request(fixture);

    http_request anonymous;
    anonymous.path_params["id"] = id;
    CHECK(fixture.routes.shown(anonymous).status == http_status::unauthorized);

    const auto response = fixture.routes.shown(consent_signed_in(id));
    REQUIRE(response.status == http_status::ok);
    const auto shown = boost::json::parse(response.body).as_object();
    CHECK(shown.at("clientName").as_string() == "Example Client");
    CHECK(shown.at("clientUri").as_string() == "https://client.example");
    CHECK(shown.at("redirectHost").as_string() == "client.example");
    CHECK(shown.at("agentName").as_string().starts_with("Example-Client-"));

    CHECK(fixture.routes.shown(consent_signed_in("another")).status == http_status::not_found);
}

TEST_CASE("an_approval_makes_the_grant_and_answers_a_code_once", "[oauth][authorize]") {
    consent_fixture fixture;
    const auto id = consent_kept_request(fixture);
    const auto body = R"({"approve":true,"role":"Viewer","validDays":7})";

    const auto response = fixture.routes.decide(consent_signed_in(id, body));

    REQUIRE(response.status == http_status::ok);
    REQUIRE(fixture.grants.size() == 1);
    CHECK(fixture.grants.front().agent_name.starts_with("Example-Client-"));
    CHECK(fixture.grants.front().role == "Viewer");
    CHECK(fixture.grants.front().valid_days == 7);

    const auto redirect = consent_redirect_of(response);
    const std::string prefix = consent_redirect + "?code=";
    const std::string suffix = "&state=client-state";
    REQUIRE(redirect.starts_with(prefix));
    REQUIRE(redirect.ends_with(suffix));
    const auto code =
        redirect.substr(prefix.size(), redirect.size() - prefix.size() - suffix.size());

    const auto approved = fixture.kept->redeem(code);
    REQUIRE(approved.has_value());
    CHECK(approved->key == "the-first-key");
    CHECK(approved->request.client_id == consent_client_id);
    CHECK(approved->request.resource == "https://ores.example/mcp");

    CHECK(fixture.routes.decide(consent_signed_in(id, body)).status == http_status::not_found);
    CHECK(fixture.grants.size() == 1);
}

TEST_CASE("a_refusal_answers_the_client_and_makes_no_grant", "[oauth][authorize]") {
    consent_fixture fixture;
    const auto id = consent_kept_request(fixture);

    const auto response = fixture.routes.decide(consent_signed_in(id, R"({"approve":false})"));

    REQUIRE(response.status == http_status::ok);
    const auto redirect = consent_redirect_of(response);
    CHECK(redirect.starts_with(consent_redirect + "?error=access_denied&"));
    CHECK(redirect.ends_with("&state=client-state"));
    CHECK(fixture.grants.empty());
    CHECK(fixture.routes.shown(consent_signed_in(id)).status == http_status::not_found);
}

TEST_CASE("a_grant_that_iam_refuses_leaves_the_request_to_decide_again", "[oauth][authorize]") {
    consent_fixture fixture;
    const auto id = consent_kept_request(fixture);
    fixture.answer = {.success = false, .message = "The role cannot be granted.", .key = {}};

    const auto refused =
        fixture.routes.decide(consent_signed_in(id, R"({"approve":true,"role":"Admin"})"));
    CHECK(refused.status == http_status::conflict);
    CHECK(refused.body.find("The role cannot be granted.") != std::string::npos);

    fixture.answer = {.success = true, .message = {}, .key = "the-first-key"};
    const auto approved =
        fixture.routes.decide(consent_signed_in(id, R"({"approve":true,"role":"Viewer"})"));
    CHECK(approved.status == http_status::ok);
    CHECK(fixture.grants.back().valid_days == 30);
}

TEST_CASE("a_session_that_cannot_act_yet_is_refused_and_the_request_waits", "[oauth][authorize]") {
    const auto kept = std::make_shared<oauth_authorizations>();
    bool refuse = true;
    oauth_authorization_routes routes{
        [](const std::string& id) -> std::expected<ores::http::oauth::client, std::string> {
            return ores::http::oauth::client{
                .id = id, .name = "Example Client", .uri = {}, .redirect_uris = {consent_redirect}};
        },
        [&refuse](const http_request&, const std::string&, const std::string&, int) {
            if (refuse)
                ores::http::net::record_routes::refuse(
                    http_status::forbidden, "party-required", "Choose a party first.");
            return oauth_grant_answer{.success = true, .message = {}, .key = "the-first-key"};
        },
        kept};
    const auto location = consent_location(routes.authorize(consent_authorize_request()));
    const auto id = location.substr(location.find('=') + 1);
    const auto body = R"({"approve":true,"role":"Viewer"})";

    const auto refused = routes.decide(consent_signed_in(id, body));
    CHECK(refused.status == http_status::forbidden);
    CHECK(refused.body.find("party-required") != std::string::npos);

    refuse = false;
    CHECK(routes.decide(consent_signed_in(id, body)).status == http_status::ok);
}

TEST_CASE("a_grant_serves_a_number_of_days_iam_allows", "[oauth][authorize]") {
    consent_fixture fixture;
    const auto id = consent_kept_request(fixture);

    for (const auto* days : {"0", "-1", "91", "4294967326", "\"7\"", "1.5"}) {
        INFO(days);
        const auto body =
            std::string(R"({"approve":true,"role":"Viewer","validDays":)") + days + "}";
        CHECK(fixture.routes.decide(consent_signed_in(id, body)).status ==
              http_status::bad_request);
    }
    CHECK(fixture.grants.empty());

    CHECK(fixture.routes
              .decide(consent_signed_in(id, R"({"approve":true,"role":"Viewer","validDays":90})"))
              .status == http_status::ok);
    CHECK(fixture.grants.back().valid_days == 90);
}

TEST_CASE("another_person_cannot_read_or_decide_a_request_somebody_read", "[oauth][authorize]") {
    consent_fixture fixture;
    const auto id = consent_kept_request(fixture);
    REQUIRE(fixture.routes.shown(consent_signed_in(id)).status == http_status::ok);

    auto other = consent_signed_in(id, R"({"approve":true,"role":"Viewer"})");
    other.authenticated_user->subject = "bob";

    CHECK(fixture.routes.shown(other).status == http_status::not_found);
    CHECK(fixture.routes.decide(other).status == http_status::not_found);
    CHECK(fixture.grants.empty());
}

TEST_CASE("a_decision_needs_a_session_and_a_stated_choice", "[oauth][authorize]") {
    consent_fixture fixture;
    const auto id = consent_kept_request(fixture);

    http_request anonymous;
    anonymous.path_params["id"] = id;
    anonymous.body = R"({"approve":true,"role":"Viewer"})";
    CHECK(fixture.routes.decide(anonymous).status == http_status::unauthorized);

    CHECK(fixture.routes.decide(consent_signed_in(id, "{}")).status == http_status::bad_request);
    CHECK(fixture.routes.decide(consent_signed_in(id, R"({"approve":true})")).status ==
          http_status::bad_request);
    CHECK(fixture.grants.empty());
    CHECK(fixture.routes.shown(consent_signed_in(id)).status == http_status::ok);
}
