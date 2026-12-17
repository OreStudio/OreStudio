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
#ifndef ORES_HTTP_ROUTES_IAM_OAUTH_AUTHORIZATION_ROUTES_HPP
#define ORES_HTTP_ROUTES_IAM_OAUTH_AUTHORIZATION_ROUTES_HPP

#include "ores.http.api/domain/http_request.hpp"
#include "ores.http.api/domain/http_response.hpp"
#include "ores.http.api/net/router.hpp"
#include "ores.http.api/oauth/client_document.hpp"
#include "ores.http.api/openapi/endpoint_registry.hpp"
#include "ores.http/routes/iam/oauth_authorizations.hpp"
#include "ores.logging/logger.hpp"
#include "ores.nats/service/nats_client.hpp"
#include <expected>
#include <functional>
#include <memory>
#include <string>
#include <string_view>

namespace ores::http::routes::iam {

/**
 * @brief What IAM answered when a person approved a client.
 */
struct oauth_grant_answer final {
    bool success = false;

    /// Why there is no grant, in IAM's words.
    std::string message;

    /// The grant's first key, which the client's code is exchanged for.
    std::string key;
};

/**
 * @brief The authorization endpoint, and what a consent page reads and writes.
 *
 * A client sends a browser to the endpoint. A request that names a client and
 * a redirect address the client's document states is kept, and the browser
 * goes to the consent page with its identifier. A person who is signed in
 * reads the request there and decides it. An approval creates the agent grant
 * a key creates, under the role the person chose, and the browser goes back to
 * the client with a code. A refusal goes back with the reason.
 */
class oauth_authorization_routes final {
public:
    /// Who a client is, from the address of its document.
    using client_finder =
        std::function<std::expected<ores::http::oauth::client, std::string>(const std::string&)>;

    /// Creates the agent grant, as the person whose session @p req carries.
    using granter = std::function<oauth_grant_answer(const http::domain::http_request& req,
                                                     const std::string& agent_name,
                                                     const std::string& role,
                                                     int valid_days)>;

    /// The page a person decides on, and the one that states a refusal.
    static constexpr std::string_view consent_path = "/consent";

    /**
     * @brief The granter a gateway runs: IAM's own operation, sent over NATS.
     */
    static granter granting_through(ores::nats::service::nats_client& session);

    oauth_authorization_routes(client_finder find_client,
                               granter grant,
                               std::shared_ptr<oauth_authorizations> kept);

    void register_routes(const std::shared_ptr<http::net::router>& router,
                         const std::shared_ptr<http::openapi::endpoint_registry>& registry);

    /// Checks a client's request and sends the browser to the consent page.
    http::domain::http_response authorize(const http::domain::http_request& req);

    /// What the consent page shows of a kept request.
    http::domain::http_response shown(const http::domain::http_request& req);

    /// Approves or refuses a kept request, and answers where the browser goes.
    http::domain::http_response decide(const http::domain::http_request& req);

private:
    inline static std::string_view logger_name = "ores.http.routes.iam.oauth_authorization_routes";

    static auto& lg() {
        using namespace ores::logging;
        static auto instance = make_logger(logger_name);
        return instance;
    }

    client_finder find_client_;
    granter grant_;
    std::shared_ptr<oauth_authorizations> kept_;
};

}

#endif
