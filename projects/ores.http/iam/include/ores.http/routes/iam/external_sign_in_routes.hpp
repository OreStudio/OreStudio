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
#ifndef ORES_HTTP_ROUTES_IAM_EXTERNAL_SIGN_IN_ROUTES_HPP
#define ORES_HTTP_ROUTES_IAM_EXTERNAL_SIGN_IN_ROUTES_HPP

#include "ores.http.api/domain/http_request.hpp"
#include "ores.http.api/domain/http_response.hpp"
#include "ores.http.api/domain/session_cookie.hpp"
#include "ores.http.api/domain/session_store.hpp"
#include "ores.http.api/net/router.hpp"
#include "ores.http.api/oidc/provider_metadata.hpp"
#include "ores.http.api/openapi/endpoint_registry.hpp"
#include "ores.http.client/net/transport.hpp"
#include "ores.http/routes/iam/pending_sign_in.hpp"
#include "ores.logging/logger.hpp"
#include "ores.nats/service/nats_client.hpp"
#include "ores.security/jwt/jwt_authenticator.hpp"
#include <functional>
#include <memory>
#include <mutex>
#include <optional>
#include <string>
#include <string_view>
#include <unordered_map>

namespace ores::http::routes::iam {

/**
 * @brief The door a person signs in through when their account lives at a
 * provider: which providers this address offers, the way out to one, and the
 * way back.
 *
 * All three answer without a session, because the person who reads them holds
 * none. The way back is where one is issued, and IAM issues it exactly as a
 * password sign-in does: the gateway proves the provider said who the person
 * is, hands IAM the issuer and subject it checked, and keeps the token the
 * answer carries in the cookie it already uses.
 */
class external_sign_in_routes final {
public:
    using verifier_finder =
        std::function<std::shared_ptr<ores::security::jwt::jwt_authenticator>()>;

    /**
     * @brief Resolves a secret the provider row names, or nothing when this
     * deployment cannot resolve one.
     *
     * The token exchange is the one place a sign-in needs a value that must not
     * be read back, so the door is handed a resolver rather than a store: the
     * application knows which consumer this unit runs as and which vault holds
     * the value, and the door knows only the name.
     *
     * @param name The secret's name in the vault, as the provider row states it.
     * @return The plaintext, or nothing when the deployment placed no key for
     * this unit.
     *
     * @throws std::runtime_error When the vault refuses, which the door reports
     * rather than mistaking for an empty secret.
     */
    using secret_resolver = std::function<std::optional<std::string>(const std::string& name)>;

    external_sign_in_routes(ores::nats::service::nats_client& session,
                            std::shared_ptr<http::domain::session_store> sessions,
                            verifier_finder find_verifier,
                            http::domain::cookie_settings cookie,
                            ores::http::client::net::transport& transport,
                            secret_resolver resolve_secret);

    void register_routes(std::shared_ptr<http::net::router> router,
                         std::shared_ptr<http::openapi::endpoint_registry> registry);

private:
    inline static std::string_view logger_name = "ores.http.routes.iam.external_sign_in_routes";

    static auto& lg() {
        using namespace ores::logging;
        static auto instance = make_logger(logger_name);
        return instance;
    }

    /**
     * @brief Runs one route's work and answers with the refusal it raises.
     *
     * A route that forwards to a service does not get a refusal back: the
     * forward throws it, and it is deliberately not a standard exception. A
     * route that leaves it uncaught gives the browser no answer at all, so
     * every handler here is entered through this call and a refusal becomes the
     * status and sentence it states.
     */
    http::domain::http_response answered(const std::function<http::domain::http_response()>& work);

    /**
     * @brief Runs the provider's return and answers a refusal at the screen.
     *
     * The return address is reached by a browser, so its refusals are a
     * redirect to the screen that began the flow, with the reason in the
     * address, and never a page of JSON in somebody's tab.
     */
    http::domain::http_response
    answered_at_the_screen(const http::domain::http_request& req,
                           const std::function<http::domain::http_response()>& work);

    /**
     * @brief Answers the browser that came back from a provider with the reason
     * it was refused.
     *
     * The return address is reached by a browser, so a refusal there is a
     * redirect to the screen that began the flow, with the code in the address,
     * and never a page of JSON in somebody's tab. The sentence stays in
     * the log, where an operator reads it.
     */
    http::domain::http_response back_to_the_screen(const http::domain::http_request& req,
                                                   std::string_view code,
                                                   std::string_view sentence);

    http::domain::http_response providers(const http::domain::http_request& req);
    http::domain::http_response start(const http::domain::http_request& req);
    http::domain::http_response callback(const http::domain::http_request& req);

    /// Begins a link: proves the caller's password, then sends the browser on.
    http::domain::http_response link_start(const http::domain::http_request& req);

    /// The caller's own links, as the screen lists them.
    http::domain::http_response links(const http::domain::http_request& req);

    /// Removes one of the caller's own links.
    http::domain::http_response unlink(const http::domain::http_request& req);

    /**
     * @brief Sends the browser to @p code for @p intent, holding the flow.
     *
     * @param account_id The account a link is made for, empty for a sign-in.
     */
    http::domain::http_response begin_at_provider(const http::domain::http_request& req,
                                                  const std::string& code,
                                                  pending_intent intent,
                                                  std::string account_id);

    /// The provider's discovery document, read once and kept.
    std::optional<oidc::provider_metadata> metadata_of(const std::string& issuer);

    /**
     * @brief The key @p kid names, read from the provider's key set and kept.
     *
     * @param refresh Read the set again even when a key of that name is held,
     * which is what a provider that rotated the key behind the same kid leaves
     * a caller to do: the material changed and the name did not.
     */
    std::optional<std::string>
    key_of(const std::string& jwks_uri, const std::string& kid, bool refresh = false);

    ores::nats::service::nats_client& session_;
    std::shared_ptr<http::domain::session_store> sessions_;
    verifier_finder find_verifier_;
    http::domain::cookie_settings cookie_;
    ores::http::client::net::transport& transport_;
    secret_resolver resolve_secret_;
    pending_sign_ins pending_;

    std::mutex cache_mutex_;
    std::unordered_map<std::string, oidc::provider_metadata> metadata_;
    std::unordered_map<std::string, std::string> keys_;
};

}

#endif
