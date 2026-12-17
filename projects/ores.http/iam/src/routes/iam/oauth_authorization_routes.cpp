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
#include "ores.http/routes/iam/oauth_authorization_routes.hpp"
#include "ores.http.api/net/rate_limiter.hpp"
#include "ores.http.api/net/record_routes.hpp"
#include "ores.http.api/oauth/authorization_request.hpp"
#include "ores.http.api/oauth/metadata.hpp"
#include "ores.http.api/oidc/provider_metadata.hpp"
#include "ores.http.nats/forwarding.hpp"
#include "ores.iam.api/messaging/agent_grant_operations_protocol.hpp"
#include <boost/json.hpp>
#include <cstdint>
#include <utility>

namespace ores::http::routes::iam {

using ores::http::domain::http_request;
using ores::http::domain::http_response;
using ores::http::domain::http_status;
namespace oauth = ores::http::oauth;
namespace rr = ores::http::net::record_routes;

namespace {

constexpr int default_valid_days = 30;

/// IAM's own limit, checked here so a number no int holds never reaches the cast.
constexpr std::int64_t longest_valid_days = 90;

http_response sent_to(const std::string& address) {
    http_response response;
    response.status = http_status::found;
    response.set_header("Location", address);
    response.set_header("Cache-Control", "no-store");
    return response;
}

/*
 * A request whose client or redirect address is not trusted is never answered
 * at the address it names: that would make this server send a browser wherever
 * a caller says. The consent page states the refusal instead.
 */
http_response refused_on_the_page(std::string_view code) {
    return sent_to(std::string(oauth_authorization_routes::consent_path) +
                   "?refused=" + std::string(code));
}

/*
 * An OAuth error, sent to the client's redirect address. The address was
 * matched against the client's document, so it parses. If it ever did not,
 * the browser goes to the refusal page and never to an empty address.
 */
http_response answered_at_the_client(const std::string& redirect_uri,
                                     const std::string& state,
                                     std::string_view code,
                                     std::string_view description) {
    const auto address = oauth::redirect_with(redirect_uri,
                                              {{"error", std::string(code)},
                                               {"error_description", std::string(description)},
                                               {"state", state}});
    return address.empty() ? refused_on_the_page("invalid-request") : sent_to(address);
}

http_response where_to_go(const std::string& address) {
    boost::json::object answer;
    answer["redirect"] = address;
    auto response = http_response::json(boost::json::serialize(answer));
    response.set_header("Cache-Control", "no-store");
    return response;
}

http_response not_found() {
    return rr::refused(http_status::not_found,
                       "request-not-found",
                       "This request was decided already, or it waited too long. Start "
                       "again from the client.");
}

}

oauth_authorization_routes::oauth_authorization_routes(client_finder find_client,
                                                       granter grant,
                                                       std::shared_ptr<oauth_authorizations> kept)
    : find_client_(std::move(find_client))
    , grant_(std::move(grant))
    , kept_(std::move(kept)) {}

oauth_authorization_routes::granter
oauth_authorization_routes::granting_through(ores::nats::service::nats_client& session) {
    return [&session](const http_request& req,
                      const std::string& agent_name,
                      const std::string& role,
                      int valid_days) {
        ores::iam::messaging::create_agent_grant_request request;
        request.agent_name = agent_name;
        request.role = role;
        request.valid_days = valid_days;
        // A person who approves a client again states what it may do from
        // then on, so the earlier grant of that client is replaced.
        request.replace_active = true;
        const auto answer = ores::http::forwarding::forward(req, session, request);
        return oauth_grant_answer{
            .success = answer.success, .message = answer.message, .key = answer.key};
    };
}

http_response oauth_authorization_routes::authorize(const http_request& req) {
    const oauth::authorization_parameters asked{
        .response_type = req.get_query_param("response_type"),
        .client_id = req.get_query_param("client_id"),
        .redirect_uri = req.get_query_param("redirect_uri"),
        .state = req.get_query_param("state"),
        .code_challenge = req.get_query_param("code_challenge"),
        .code_challenge_method = req.get_query_param("code_challenge_method"),
        .resource = req.get_query_param("resource")};

    const auto base = oauth::base_address(req);
    if (!base)
        return refused_on_the_page("invalid-request");
    if (oauth::client_identifier_refusal(asked.client_id))
        return refused_on_the_page("unknown-client");
    const auto client = find_client_(asked.client_id);
    if (!client) {
        ORES_LOG_SEV(lg(), ores::logging::info)
            << "A client asked for a code and is not known: " << client.error();
        return refused_on_the_page("unknown-client");
    }
    if (!oauth::allows_redirect(*client, asked.redirect_uri))
        return refused_on_the_page("redirect-not-stated");

    const auto request =
        oauth::read_authorization_request(asked, *base + std::string(oauth::resource_path));
    if (!request)
        return answered_at_the_client(
            asked.redirect_uri, asked.state, request.error().code, request.error().description);

    const auto id = kept_->ask(oauth_asked{.request = *request, .client = *client});
    if (!id)
        return answered_at_the_client(asked.redirect_uri,
                                      asked.state,
                                      "temporarily_unavailable",
                                      "Too many requests wait for a decision. Try again later.");
    return sent_to(std::string(consent_path) + "?request=" + oidc::form_encode(*id));
}

http_response oauth_authorization_routes::shown(const http_request& req) {
    if (!req.authenticated_user)
        return rr::refused(
            http_status::unauthorized, "not-signed-in", "Sign in to read this request.");
    const auto asked = kept_->find(req.get_path_param("id"), req.authenticated_user->subject);
    if (!asked)
        return not_found();

    boost::json::object answer;
    answer["clientName"] = asked->client.name;
    answer["clientUri"] = asked->client.uri;
    answer["clientId"] = asked->client.id;
    answer["redirectHost"] = oauth::redirect_authority(asked->request.redirect_uri);
    answer["agentName"] = oauth::agent_name_of(asked->client.name, asked->client.id);
    auto response = http_response::json(boost::json::serialize(answer));
    response.set_header("Cache-Control", "no-store");
    return response;
}

http_response oauth_authorization_routes::decide(const http_request& req) {
    if (!req.authenticated_user)
        return rr::refused(
            http_status::unauthorized, "not-signed-in", "Sign in to decide this request.");

    bool approve = false;
    std::string role;
    int valid_days = default_valid_days;
    boost::system::error_code error;
    const auto parsed = boost::json::parse(req.body, error);
    const auto* body = error ? nullptr : parsed.if_object();
    const auto* approved = body != nullptr ? body->if_contains("approve") : nullptr;
    if (approved == nullptr || !approved->is_bool())
        return rr::refused(
            http_status::bad_request, "invalid-request", "State whether you approve.");
    approve = approved->as_bool();
    if (const auto* value = body->if_contains("role"); value != nullptr && value->is_string())
        role = std::string(value->as_string());
    if (const auto* value = body->if_contains("validDays"); value != nullptr) {
        const auto days = value->is_int64() ? value->as_int64() : 0;
        if (days < 1 || days > longest_valid_days)
            return rr::refused(
                http_status::bad_request, "invalid-request", "A grant serves from 1 to 90 days.");
        valid_days = static_cast<int>(days);
    }
    if (approve && role.empty())
        return rr::refused(
            http_status::bad_request, "invalid-request", "Choose the role the client acts under.");

    const auto id = req.get_path_param("id");
    const auto asked = kept_->claim(id, req.authenticated_user->subject);
    if (!asked)
        return not_found();
    const auto& request = asked->request;

    if (!approve) {
        kept_->close(id);
        return where_to_go(
            oauth::redirect_with(request.redirect_uri,
                                 {{"error", "access_denied"},
                                  {"error_description", "The person refused the request."},
                                  {"state", request.state}}));
    }

    oauth_grant_answer granted;
    try {
        granted = grant_(
            req, oauth::agent_name_of(asked->client.name, asked->client.id), role, valid_days);
    } catch (const rr::refusal& refusal) {
        /*
         * The forwarding refuses in its own type, for a session that cannot
         * act yet: one that has chosen no party, or one that has ended.
         */
        kept_->release(id);
        return rr::answer(refusal);
    } catch (const std::exception& e) {
        kept_->release(id);
        ORES_LOG_SEV(lg(), ores::logging::error)
            << "The grant could not be asked for: " << e.what();
        return rr::refused(
            http_status::bad_gateway, "upstream-unavailable", std::string(rr::unanswered));
    }
    if (!granted.success || granted.key.empty()) {
        kept_->release(id);
        return rr::refused(http_status::conflict,
                           "grant-refused",
                           granted.message.empty() ? "The grant could not be made." :
                                                     granted.message);
    }

    const auto code = kept_->approve(oauth_approved{.request = request, .key = granted.key});
    kept_->close(id);
    if (!code) {
        ORES_LOG_SEV(lg(), ores::logging::error)
            << "A grant was made for " << asked->client.id << " and no code could be made for it.";
        return where_to_go(
            oauth::redirect_with(request.redirect_uri,
                                 {{"error", "server_error"},
                                  {"error_description", "No code could be made. Ask again."},
                                  {"state", request.state}}));
    }
    ORES_LOG_SEV(lg(), ores::logging::info)
        << "A person approved the client " << asked->client.id << " under the role " << role;
    return where_to_go(
        oauth::redirect_with(request.redirect_uri, {{"code", *code}, {"state", request.state}}));
}

void oauth_authorization_routes::register_routes(
    const std::shared_ptr<http::net::router>& router,
    const std::shared_ptr<http::openapi::endpoint_registry>& registry) {
    /*
     * A caller names the address this server reads the client's document from,
     * so the endpoint runs under the policy that bounds sign-in attempts.
     */
    const auto authorize_route =
        router->get(std::string(oauth::authorization_path))
            .catalogue("auth_get_oauth_authorize", "auth", "authorization_server", false)
            .summary("Ask a person to let a client act for them")
            .description("The OAuth 2.1 authorization endpoint. Answers with a redirect.")
            .auth_optional()
            .rate_limit(ores::http::net::rate_policies::credential)
            .handler([this](const http_request& req) -> boost::asio::awaitable<http_response> {
                co_return authorize(req);
            })
            .tags({"auth"})
            .build();
    router->add_route(authorize_route);
    registry->register_route(authorize_route);
    const auto request_route =
        router->get("/api/oauth/requests/{id}")
            .catalogue("auth_get_oauth_request", "auth", "authorization_server", false)
            .summary("What a client asks a person for")
            .auth_required()
            .handler([this](const http_request& req) -> boost::asio::awaitable<http_response> {
                co_return shown(req);
            })
            .tags({"auth"})
            .build();
    router->add_route(request_route);
    registry->register_route(request_route);
    const auto decision_route =
        router->post("/api/oauth/requests/{id}/decision")
            .catalogue("auth_post_oauth_request_decision", "auth", "authorization_server", true)
            .summary("Approve or refuse what a client asks for")
            .auth_required()
            .json_body()
            .handler([this](const http_request& req) -> boost::asio::awaitable<http_response> {
                co_return decide(req);
            })
            .tags({"auth"})
            .build();
    router->add_route(decision_route);
    registry->register_route(decision_route);
}

}
