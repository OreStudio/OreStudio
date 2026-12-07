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
#ifndef ORES_HTTP_API_OAUTH_METADATA_HPP
#define ORES_HTTP_API_OAUTH_METADATA_HPP

#include "ores.http.api/domain/http_request.hpp"
#include "ores.http.api/export.hpp"
#include <memory>
#include <optional>
#include <string>
#include <string_view>

namespace ores::http::net {
class router;
}

namespace ores::http::openapi {
class endpoint_registry;
}

/**
 * @brief What ORE publishes about itself as an OAuth 2.1 authorization server
 * and as the resource that server protects.
 *
 * A client that is refused at the resource reads these documents to find where
 * a person signs in, so nothing about ORE is configured in the client. Every
 * address in them is built from the address the request arrived at.
 */
namespace ores::http::oauth {

/// The resource the authorization server protects, as a path of the gateway.
inline constexpr std::string_view resource_path = "/mcp";

/// Where a person approves a client.
inline constexpr std::string_view authorization_path = "/oauth/authorize";

/// Where a code becomes a token.
inline constexpr std::string_view token_path = "/oauth/token";

/// Where the resource says which authorization server protects it (RFC 9728).
inline constexpr std::string_view protected_resource_metadata_path =
    "/.well-known/oauth-protected-resource";

/// Where the authorization server says what it serves (RFC 8414).
inline constexpr std::string_view authorization_server_metadata_path =
    "/.well-known/oauth-authorization-server";

/**
 * @brief The scheme and authority the request arrived at, as the client saw
 * them.
 *
 * A proxy in front of the gateway states both in =X-Forwarded-Proto= and
 * =X-Forwarded-Host=. Without them the scheme is http and the authority is the
 * =Host= header's.
 *
 * Nothing is answered for a request that names no authority, a scheme other
 * than http or https, or an authority with a character no host and port hold:
 * the value is written into documents and a quoted header, and a caller chooses
 * it.
 */
[[nodiscard]] ORES_HTTP_API_EXPORT std::optional<std::string>
base_address(const domain::http_request& req);

/**
 * @brief The protected resource metadata for the gateway at @p base, as JSON.
 */
[[nodiscard]] ORES_HTTP_API_EXPORT std::string protected_resource_metadata(std::string_view base);

/**
 * @brief The authorization server metadata for the gateway at @p base, as JSON.
 */
[[nodiscard]] ORES_HTTP_API_EXPORT std::string authorization_server_metadata(std::string_view base);

/**
 * @brief The =WWW-Authenticate= value a refusal at the resource carries, which
 * names the protected resource metadata of the gateway at @p base.
 */
[[nodiscard]] ORES_HTTP_API_EXPORT std::string bearer_challenge(std::string_view base);

/**
 * @brief The =WWW-Authenticate= value for a refusal of @p req at the resource:
 * the challenge above, or a bare =Bearer= when the request names no address
 * the gateway will repeat.
 */
[[nodiscard]] ORES_HTTP_API_EXPORT std::string
bearer_challenge_for(const domain::http_request& req);

/**
 * @brief Serves the two documents, the first also at the path the resource's
 * own path is appended to. None needs a credential.
 */
ORES_HTTP_API_EXPORT void
register_routes(const std::shared_ptr<net::router>& router,
                const std::shared_ptr<openapi::endpoint_registry>& registry);

}

#endif
