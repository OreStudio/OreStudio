/* -*- mode: c++; tab-width: 4; indent-tabs-mode: nil; c-basic-offset: 4 -*-
 *
 * Copyright (C) 2025 Marco Craveiro <marco.craveiro@gmail.com>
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
#ifndef ORES_HTTP_DOMAIN_ROUTE_HPP
#define ORES_HTTP_DOMAIN_ROUTE_HPP

#include "ores.http.api/domain/body_sink.hpp"
#include "ores.http.api/domain/http_method.hpp"
#include "ores.http.api/domain/http_request.hpp"
#include "ores.http.api/domain/http_response.hpp"
#include "ores.http.api/export.hpp"
#include <boost/asio/awaitable.hpp>
#include <functional>
#include <memory>
#include <optional>
#include <regex>
#include <string>
#include <vector>

namespace ores::http::domain {

/**
 * @brief Describes a query parameter for OpenAPI.
 *
 * The type and format follow the OpenAPI schema conventions: a type such as
 * "string", narrowed by a format such as "uuid" or "date" where one applies.
 */
struct query_param final {
    std::string name;
    std::string type = "string";
    std::string format;
    bool required = false;
    std::string description;
    std::optional<std::string> default_value;
};

/**
 * @brief Describes the request body schema for OpenAPI.
 *
 * The schema the route publishes comes from the type's wire shape, so it states
 * the bytes the codec writes rather than a second description of them.
 * from C++ types, ensuring the schema always matches the actual serialization.
 */
struct request_body_schema final {
    std::string content_type = "application/json";
    bool required = true;
    std::string json_schema;
    std::string example_json;
};

/**
 * @brief Describes the response schema for OpenAPI.
 *
 * The schema the route publishes comes from the type's wire shape, so it states
 * the bytes the codec writes rather than a second description of them.
 * from C++ types, ensuring the schema always matches the actual serialization.
 */
struct response_schema final {
    std::string status_code = "200";
    std::string description = "Successful response";
    std::string content_type = "application/json";
    std::string json_schema;
    std::string example_json;
};

/**
 * @brief Handler function type for HTTP requests.
 */
using request_handler = std::function<boost::asio::awaitable<http_response>(const http_request&)>;

/**
 * @brief Where a route belongs in the operation catalogue an LLM agent walks,
 * and how it is described.
 *
 * The tool is the route's stable name, which no path change moves. The area is
 * one of the published areas, the entity the collection within it, and writes
 * says whether the route changes anything: the method alone does not, because
 * some POST routes only read. A route that names no tool, area or entity is
 * undeclared, and the server refuses to start with one.
 */
struct route_catalogue final {
    std::string tool;
    std::string area;
    std::string entity;
    bool writes = false;
    /**
     * @brief True when a route whose method can carry a body takes none.
     *
     * Only POST, PUT, PATCH and DELETE routes use it. The catalogue then knows
     * that the route's tool needs no input. Without it, the catalogue cannot
     * tell an empty body from an undeclared one.
     */
    bool takes_no_body = false;
    /**
     * @brief True when the route is a transport, such as MCP's, that carries
     * calls to other routes.
     *
     * It changes nothing itself, so it does not write whatever its method,
     * and each call it carries is held and recorded as its own route.
     */
    bool transport = false;
    /**
     * @brief The permission the route's service checks, when the catalogue
     * knows it; empty when it does not.
     *
     * A generated entity route states it, by the rule its service's handler
     * applies. Others state none yet, and stay in every list: the service
     * still refuses a call the person may not make.
     */
    std::string permission;
    std::string summary;
    std::string description;
    std::vector<std::string> tags;

    [[nodiscard]] bool declared() const {
        return !tool.empty() && !area.empty() && !entity.empty();
    }
};

/**
 * @brief Represents a registered route with pattern matching.
 */
struct ORES_HTTP_API_EXPORT route final {
    /**
     * @brief HTTP method for this route.
     */
    http_method method;

    /**
     * @brief Original path pattern (e.g., "/users/{id}").
     */
    std::string pattern;

    /**
     * @brief Compiled regex for matching.
     */
    std::regex regex;

    /**
     * @brief Names of path parameters in order.
     */
    std::vector<std::string> param_names;

    /**
     * @brief Handler function for the route.
     */
    request_handler handler;

    /**
     * @brief Whether this route requires authentication.
     *
     * Only meaningful when auth_declared is true. A builder sets both together
     * through auth_required(), auth_optional() or roles().
     */
    bool requires_auth = false;
    /**
     * @brief True when the route is the resource ORE's authorization server
     * protects, so a refusal for want of a credential says where to get one.
     */
    bool oauth_resource = false;

    /**
     * @brief Whether the route states an authentication position at all.
     *
     * False on a route assembled by hand. The router refuses such a route
     * rather than let requires_auth's default decide access in silence.
     */
    bool auth_declared = false;

    /**
     * @brief Required roles for accessing this route (empty = any authenticated user).
     */
    std::vector<std::string> required_roles;

    /**
     * @brief Says the body of this route is a stream, and where it goes.
     *
     * Empty means the body is read into the request, which is what every JSON
     * route wants. A route that takes an object states a factory instead: the
     * session reads the body in chunks straight into the sink the factory
     * returns, so the object never sits in memory.
     *
     * The factory sees the request before its body has been read, which is what
     * lets a route that takes an object name the object from its path.
     */
    std::function<std::unique_ptr<body_sink>(const http_request&)> sink;

    /**
     * @brief The most this route will read for one request body, in bytes.
     *
     * Zero means the server's default applies. A route that accepts an upload
     * raises it; every other route keeps the small default, so a body bomb costs
     * a refusal and not the server's memory.
     */
    std::uint64_t max_body_size = 0;

    /**
     * @brief The rate policy this route runs under, by name.
     *
     * Empty means the default for the route's authentication position. Routes
     * that name the same policy share its budget.
     */
    std::string rate_policy;

    /**
     * @brief The route's place in the catalogue, and its documentation.
     */
    route_catalogue catalogue;

    /**
     * @brief Query parameters for this route.
     */
    std::vector<query_param> query_params;

    /**
     * @brief Request body schema for POST/PUT/PATCH routes.
     */
    std::optional<request_body_schema> body_schema;

    /**
     * @brief Response schema for the 200 response.
     */
    std::optional<response_schema> success_response_schema;

    /**
     * @brief Attempts to match the given path and extracts parameters.
     * @returns True if matched, with path_params populated.
     */
    bool match(const std::string& path,
               std::unordered_map<std::string, std::string>& path_params) const;
};

}

#endif
