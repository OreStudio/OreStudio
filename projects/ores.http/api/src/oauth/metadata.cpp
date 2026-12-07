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
#include "ores.http.api/oauth/metadata.hpp"
#include "ores.http.api/domain/http_response.hpp"
#include "ores.http.api/net/router.hpp"
#include "ores.http.api/openapi/endpoint_registry.hpp"
#include <boost/json.hpp>

namespace ores::http::oauth {

namespace json = boost::json;
using domain::http_request;
using domain::http_response;

std::string base_address(const http_request& req) {
    auto scheme = req.get_header("x-forwarded-proto");
    if (scheme.empty())
        scheme = "http";
    auto authority = req.get_header("x-forwarded-host");
    if (authority.empty())
        authority = req.get_header("host");
    return scheme + "://" + authority;
}

std::string protected_resource_metadata(std::string_view base) {
    const std::string issuer(base);
    json::object document;
    document["resource"] = issuer + std::string(resource_path);
    document["authorization_servers"] = json::array{issuer};
    document["bearer_methods_supported"] = json::array{"header"};
    document["resource_name"] = "ORE Studio";
    return json::serialize(document);
}

std::string authorization_server_metadata(std::string_view base) {
    const std::string issuer(base);
    json::object document;
    document["issuer"] = issuer;
    document["authorization_endpoint"] = issuer + std::string(authorization_path);
    document["token_endpoint"] = issuer + std::string(token_path);
    document["response_types_supported"] = json::array{"code"};
    document["grant_types_supported"] = json::array{"authorization_code", "refresh_token"};
    document["code_challenge_methods_supported"] = json::array{"S256"};
    document["token_endpoint_auth_methods_supported"] = json::array{"none"};
    document["client_id_metadata_document_supported"] = true;
    return json::serialize(document);
}

std::string bearer_challenge(std::string_view base) {
    return "Bearer resource_metadata=\"" + std::string(base) +
           std::string(protected_resource_metadata_path) + std::string(resource_path) + "\"";
}

void register_routes(const std::shared_ptr<net::router>& router,
                     const std::shared_ptr<openapi::endpoint_registry>& registry) {
    const auto add = [&](net::route_builder builder) {
        const auto built = builder.tags({"auth"}).auth_optional().build();
        router->add_route(built);
        registry->register_route(built);
    };
    const auto resource = [](const http_request& req) -> boost::asio::awaitable<http_response> {
        co_return http_response::json(protected_resource_metadata(base_address(req)));
    };
    add(router->get(std::string(protected_resource_metadata_path))
            .catalogue("auth_get_oauth_protected_resource", "auth", "authorization_server", false)
            .summary("Which authorization server protects this gateway")
            .description("OAuth 2.0 Protected Resource Metadata (RFC 9728).")
            .handler(resource));
    add(router->get(std::string(protected_resource_metadata_path) + std::string(resource_path))
            .catalogue(
                "auth_get_oauth_protected_resource_mcp", "auth", "authorization_server", false)
            .summary("Which authorization server protects the MCP endpoint")
            .description("OAuth 2.0 Protected Resource Metadata (RFC 9728), at the path a "
                         "client derives from the resource's own.")
            .handler(resource));
    add(router->get(std::string(authorization_server_metadata_path))
            .catalogue("auth_get_oauth_authorization_server", "auth", "authorization_server", false)
            .summary("What the authorization server serves")
            .description("OAuth 2.0 Authorization Server Metadata (RFC 8414).")
            .handler([](const http_request& req) -> boost::asio::awaitable<http_response> {
                co_return http_response::json(authorization_server_metadata(base_address(req)));
            }));
}

}
