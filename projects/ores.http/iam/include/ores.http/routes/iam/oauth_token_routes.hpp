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
#ifndef ORES_HTTP_ROUTES_IAM_OAUTH_TOKEN_ROUTES_HPP
#define ORES_HTTP_ROUTES_IAM_OAUTH_TOKEN_ROUTES_HPP

#include "ores.http.api/domain/http_request.hpp"
#include "ores.http.api/domain/http_response.hpp"
#include "ores.http.api/net/router.hpp"
#include "ores.http.api/openapi/endpoint_registry.hpp"
#include "ores.http/routes/iam/oauth_authorizations.hpp"
#include "ores.logging/logger.hpp"
#include "ores.nats/service/nats_client.hpp"
#include <chrono>
#include <expected>
#include <functional>
#include <memory>
#include <optional>
#include <string>
#include <string_view>

namespace ores::http::routes::iam {

/**
 * @brief Why IAM gave nothing for a key.
 */
enum class oauth_key_failure {
    /// The key is not one IAM serves: wrong, spent, or of a grant that ended.
    refused,
    /// IAM could not be asked. The key may be sound.
    unavailable
};

/**
 * @brief The session token IAM issued for a key, and when it stops working.
 */
struct oauth_access final {
    std::string token;
    std::chrono::system_clock::time_point expires_at;
};

/**
 * @brief The key that replaced one presented, and its session token when IAM
 * made the token with the key.
 */
struct oauth_rotated final {
    std::string key;
    std::optional<oauth_access> access;
};

/**
 * @brief The token endpoint of the authorization server.
 *
 * A client exchanges the code an approval gave it for an access token and a
 * refresh token, and later a refresh token for a new pair. The access token is
 * the session token IAM issues for the key of the agent grant. The refresh
 * token is that key: IAM replaces it at every use and keeps only its hash.
 */
class oauth_token_routes final {
public:
    /// Asks IAM for the session token of a key.
    using exchanger = std::function<std::expected<oauth_access, oauth_key_failure>(
        const std::string& key, const std::string& client_address)>;

    /// Asks IAM to replace a key with a new one of the same grant.
    using rotator = std::function<std::expected<oauth_rotated, oauth_key_failure>(
        const std::string& key, const std::string& client_address)>;

    /// The exchanger a gateway runs: IAM's own operation, sent as the gateway.
    static exchanger exchanging_through(ores::nats::service::nats_client& service);

    /// The rotator a gateway runs: IAM's own operation, sent as the gateway.
    static rotator rotating_through(ores::nats::service::nats_client& service);

    oauth_token_routes(
        std::shared_ptr<oauth_authorizations> kept,
        exchanger exchange,
        rotator rotate,
        std::function<std::chrono::system_clock::time_point()> now = [] {
            return std::chrono::system_clock::now();
        });

    void register_routes(const std::shared_ptr<http::net::router>& router,
                         const std::shared_ptr<http::openapi::endpoint_registry>& registry);

    /// Answers a token request, or refuses it in the protocol's words.
    http::domain::http_response token(const http::domain::http_request& req);

private:
    inline static std::string_view logger_name = "ores.http.routes.iam.oauth_token_routes";

    static auto& lg() {
        using namespace ores::logging;
        static auto instance = make_logger(logger_name);
        return instance;
    }

    /// The token answer for @p key, which becomes the refresh token.
    http::domain::http_response answer_for(const std::string& key,
                                           const std::string& client_address);

    /// The token answer that gives @p access with @p key as the refresh token.
    http::domain::http_response answer_with(const oauth_access& access, const std::string& key);

    std::shared_ptr<oauth_authorizations> kept_;
    exchanger exchange_;
    rotator rotate_;
    std::function<std::chrono::system_clock::time_point()> now_;
};

}

#endif
