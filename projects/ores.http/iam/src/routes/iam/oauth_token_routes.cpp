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
#include "ores.http/routes/iam/oauth_token_routes.hpp"
#include "ores.http.api/net/rate_limiter.hpp"
#include "ores.http.api/oauth/metadata.hpp"
#include "ores.http.api/oauth/token_request.hpp"
#include "ores.iam.api/messaging/agent_grant_operations_protocol.hpp"
#include "ores.nats/domain/headers.hpp"
#include "ores.nats/domain/wire_codec.hpp"
#include <algorithm>
#include <cstddef>
#include <optional>
#include <span>
#include <utility>

namespace ores::http::routes::iam {

using ores::http::domain::http_request;
using ores::http::domain::http_response;
using ores::http::domain::http_status;
namespace oauth = ores::http::oauth;

namespace {

/*
 * RFC 6749 section 5.1: a token answer, and a refusal with it, is never kept
 * by a cache.
 */
http_response token_not_stored(http_response response) {
    response.set_header("Cache-Control", "no-store");
    response.set_header("Pragma", "no-cache");
    return response;
}

http_response token_refused(std::string code, std::string description) {
    return token_not_stored(http_response::json(
        oauth::token_refusal({std::move(code), std::move(description)}), http_status::bad_request));
}

http_response token_unavailable() {
    auto response = http_response::json(
        oauth::token_refusal({"temporarily_unavailable", "The token could not be made now."}),
        http_status::service_unavailable);
    response.set_header("Retry-After", "5");
    return token_not_stored(std::move(response));
}

/// IAM's answer to a request the gateway sends as itself, or nothing.
template <typename Request>
std::optional<typename Request::response_type>
token_asked_of_iam(ores::nats::service::nats_client& service, const Request& request) {
    const auto wire = ores::nats::default_wire_codec().encode(request);
    const auto reply =
        service.authenticated_request(Request::nats_subject, std::span<const std::byte>(wire));
    if (reply.headers.contains(std::string(ores::nats::headers::x_error)))
        return std::nullopt;
    const auto decoded =
        ores::nats::default_wire_codec().decode<typename Request::response_type>(reply.data);
    return decoded ? std::optional(*decoded) : std::nullopt;
}

}

oauth_token_routes::exchanger
oauth_token_routes::exchanging_through(ores::nats::service::nats_client& service) {
    return [&service](const std::string& key, const std::string& client_address)
               -> std::expected<oauth_access, oauth_key_failure> {
        ores::iam::messaging::exchange_agent_key_request request;
        request.key = key;
        request.client_address = client_address;
        try {
            const auto answer = token_asked_of_iam(service, request);
            if (!answer || (answer->success && answer->token.empty()) ||
                (!answer->success && answer->message.starts_with("[unavailable]")))
                return std::unexpected(oauth_key_failure::unavailable);
            if (!answer->success)
                return std::unexpected(oauth_key_failure::refused);
            return oauth_access{.token = answer->token,
                                .expires_at = std::chrono::system_clock::time_point(
                                    std::chrono::seconds(answer->expires_at))};
        } catch (const std::exception& e) {
            ORES_LOG_SEV(lg(), ores::logging::warn) << "A key could not be exchanged: " << e.what();
            return std::unexpected(oauth_key_failure::unavailable);
        }
    };
}

oauth_token_routes::rotator
oauth_token_routes::rotating_through(ores::nats::service::nats_client& service) {
    return [&service](const std::string& key, const std::string& client_address)
               -> std::expected<oauth_rotated, oauth_key_failure> {
        ores::iam::messaging::rotate_agent_key_request request;
        request.key = key;
        request.client_address = client_address;
        try {
            const auto answer = token_asked_of_iam(service, request);
            if (!answer || (answer->success && answer->key.empty()))
                return std::unexpected(oauth_key_failure::unavailable);
            if (!answer->success)
                return std::unexpected(oauth_key_failure::refused);
            oauth_rotated rotated{.key = answer->key, .access = std::nullopt};
            if (!answer->token.empty())
                rotated.access = oauth_access{.token = answer->token,
                                              .expires_at = std::chrono::system_clock::time_point(
                                                  std::chrono::seconds(answer->expires_at))};
            return rotated;
        } catch (const std::exception& e) {
            ORES_LOG_SEV(lg(), ores::logging::warn) << "A key could not be replaced: " << e.what();
            return std::unexpected(oauth_key_failure::unavailable);
        }
    };
}

oauth_token_routes::oauth_token_routes(std::shared_ptr<oauth_authorizations> kept,
                                       exchanger exchange,
                                       rotator rotate,
                                       std::function<std::chrono::system_clock::time_point()> now)
    : kept_(std::move(kept))
    , exchange_(std::move(exchange))
    , rotate_(std::move(rotate))
    , now_(std::move(now)) {}

http_response oauth_token_routes::answer_for(const std::string& key,
                                             const std::string& client_address) {
    const auto access = exchange_(key, client_address);
    if (!access)
        return access.error() == oauth_key_failure::unavailable ?
                   token_unavailable() :
                   token_refused("invalid_grant", "The grant has ended.");
    return answer_with(*access, key);
}

http_response oauth_token_routes::answer_with(const oauth_access& access, const std::string& key) {
    const auto lasts =
        std::chrono::duration_cast<std::chrono::seconds>(access.expires_at - now_()).count();
    return token_not_stored(http_response::json(
        oauth::token_answer(access.token, std::max<std::int64_t>(lasts, 0), key)));
}

http_response oauth_token_routes::token(const http_request& req) {
    const auto asked = oauth::read_token_form(req.body);
    if (!asked)
        return token_refused(asked.error().code, asked.error().description);

    if (asked->grant_type == "authorization_code") {
        /*
         * The code is spent whatever follows, so a caller that holds a code
         * and not its verifier gets one try.
         */
        const auto approved = kept_->redeem(asked->code);
        if (!approved)
            return token_refused("invalid_grant",
                                 "The code is not known, was used, or waited too long.");
        if (const auto fault = oauth::code_exchange_fault(*asked, approved->request))
            return token_refused(fault->code, fault->description);
        return answer_for(approved->key, req.remote_address);
    }

    if (asked->grant_type == "refresh_token") {
        if (asked->refresh_token.empty())
            return token_refused("invalid_request", "State the refresh token.");
        const auto replaced = rotate_(asked->refresh_token, req.remote_address);
        if (!replaced)
            return replaced.error() == oauth_key_failure::unavailable ?
                       token_unavailable() :
                       token_refused("invalid_grant",
                                     "The refresh token is not one this server serves.");
        return replaced->access ? answer_with(*replaced->access, replaced->key) :
                                  answer_for(replaced->key, req.remote_address);
    }

    return token_refused("unsupported_grant_type",
                         "This server exchanges a code or a refresh token only.");
}

void oauth_token_routes::register_routes(
    const std::shared_ptr<http::net::router>& router,
    const std::shared_ptr<http::openapi::endpoint_registry>& registry) {
    /*
     * A caller presents a code or a key it may be guessing, so the endpoint
     * runs under the policy that bounds sign-in attempts.
     */
    const auto token_route =
        router->post(std::string(oauth::token_path))
            .catalogue("auth_post_oauth_token", "auth", "authorization_server", true)
            .summary("Exchange a code or a refresh token for tokens")
            .description("The OAuth 2.1 token endpoint. Takes a form and answers JSON.")
            .tags({"auth"})
            .auth_optional()
            .rate_limit(ores::http::net::rate_policies::credential)
            .form_body()
            .handler([this](const http_request& req) -> boost::asio::awaitable<http_response> {
                co_return token(req);
            })
            .build();
    router->add_route(token_route);
    registry->register_route(token_route);
}

}
