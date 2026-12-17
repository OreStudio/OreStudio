# -*- mode: cmake; cmake-tab-width: 4; indent-tabs-mode: nil -*-
#
# Copyright (C) 2026 Marco Craveiro <marco.craveiro@gmail.com>
#
# This program is free software; you can redistribute it and/or modify it under
# the terms of the GNU General Public License as published by the Free Software
# Foundation; either version 3 of the License, or (at your option) any later
# version.
#
# This program is distributed in the hope that it will be useful, but WITHOUT
# ANY WARRANTY; without even the implied warranty of MERCHANTABILITY or FITNESS
# FOR A PARTICULAR PURPOSE. See the GNU General Public License for more
# details.
#
# You should have received a copy of the GNU General Public License along with
# this program; if not, write to the Free Software Foundation, Inc., 51
# Franklin Street, Fifth Floor, Boston, MA 02110-1301, USA.
#
# AUTO-GENERATED FILE - DO NOT EDIT MANUALLY
# Template: cmake_component_files_src.mustache
# To modify, update the template and regenerate.
set(files
    "assistant/answer.cpp"
    "assistant/llama.cpp"
    "assistant/turn.cpp"
    "domain/catalogue_rules.cpp"
    "domain/http_request.cpp"
    "domain/http_response.cpp"
    "domain/route.cpp"
    "domain/session_cookie.cpp"
    "domain/session_store.cpp"
    "mcp/catalogue_tools.cpp"
    "mcp/endpoint.cpp"
    "mcp/operation_catalogue.cpp"
    "mcp/session_registry.cpp"
    "messaging/http_info_protocol_codec.cpp"
    "net/client_address.cpp"
    "net/cors.cpp"
    "net/http_server.cpp"
    "net/http_server_options.cpp"
    "net/http_session.cpp"
    "net/image_answer.cpp"
    "net/rate_limiter.cpp"
    "net/record_routes.cpp"
    "net/router.cpp"
    "net/server_counters.cpp"
    "net/view_answer.cpp"
    "oauth/authorization_request.cpp"
    "oauth/client_document.cpp"
    "oauth/metadata.cpp"
    "oauth/token_request.cpp"
    "oidc/base64url.cpp"
    "oidc/id_token.cpp"
    "oidc/jwks.cpp"
    "oidc/pkce.cpp"
    "oidc/provider_metadata.cpp"
    "openapi/endpoint_registry.cpp"
)

# The headers are listed for the install and IDE targets.
set(HEADERS
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.http.api/assistant/answer.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.http.api/assistant/llama.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.http.api/assistant/turn.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.http.api/domain/awaitable_body_source.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.http.api/domain/bearer_exchange.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.http.api/domain/body_sink.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.http.api/domain/body_source.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.http.api/domain/catalogue_rules.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.http.api/domain/http_method.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.http.api/domain/http_request.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.http.api/domain/http_response.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.http.api/domain/http_status.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.http.api/domain/route.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.http.api/domain/session_cookie.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.http.api/domain/session_store.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.http.api/export.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.http.api/mcp/catalogue_tools.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.http.api/mcp/endpoint.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.http.api/mcp/operation_catalogue.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.http.api/mcp/session_registry.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.http.api/mcp/tools.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.http.api/messaging/http_info_protocol.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.http.api/net/classification_routes.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.http.api/net/client_address.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.http.api/net/cors.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.http.api/net/http_server.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.http.api/net/http_server_options.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.http.api/net/http_session.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.http.api/net/image_answer.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.http.api/net/json_shape.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.http.api/net/rate_limiter.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.http.api/net/record_routes.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.http.api/net/router.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.http.api/net/server_counters.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.http.api/net/session_bytes_accumulator.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.http.api/net/view_answer.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.http.api/net/worker_pool.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.http.api/oauth/authorization_request.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.http.api/oauth/client_document.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.http.api/oauth/metadata.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.http.api/oauth/token_request.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.http.api/oidc/base64url.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.http.api/oidc/id_token.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.http.api/oidc/jwks.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.http.api/oidc/pkce.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.http.api/oidc/provider_metadata.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.http.api/openapi/endpoint_registry.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.http.api/ores.http.api.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.http.api/ores.http.hpp"
)
