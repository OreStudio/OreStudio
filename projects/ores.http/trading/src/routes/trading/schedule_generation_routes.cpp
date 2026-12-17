/* -*- mode: c++; tab-width: 4; indent-tabs-mode: nil; c-basic-offset: 4 -*-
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
/**
 * AUTO-GENERATED FILE - DO NOT EDIT MANUALLY
 * Template: cpp_http_route_operation_implementation.cpp.mustache
 * To modify, update the template and regenerate.
 */
#include "ores.http/routes/trading/schedule_generation_routes.hpp"
#include "ores.http.nats/forwarding.hpp"
#include "ores.trading.api/messaging/schedule_generation_protocol.hpp"
#include "ores.utility/codec/wire_traits_fwd.hpp"
#include <exception>
#include <memory>
#include <optional>
#include <string>
#include <string_view>
#include <utility>

namespace ores::http::routes::trading {

using namespace logging;
using ores::http::domain::http_request;
using ores::http::domain::http_response;
using ores::http::domain::http_status;
using ores::nats::service::nats_client;
namespace messaging = ores::trading::messaging;

namespace {

/**
 * @brief The request a body states, or nothing when it states none.
 *
 * The request's own codec reads it, so this unit needs no shape of the types the
 * request holds.
 */
template <typename T>
std::optional<T> schedule_generation_read_body(std::string_view body) {
    try {
        return ores::utility::codec::wire_traits<T>::read_json(body);
    } catch (const std::exception&) {
        return std::nullopt;
    }
}

}

boost::asio::awaitable<http_response>
schedule_generation_routes::handle_generate_schedules(const http_request& req,
                                                      nats_client& session) {
    using request_type = messaging::generate_schedules_request;
    try {
        const auto parsed = schedule_generation_read_body<request_type>(req.body);
        if (!parsed) {
            co_return http_response::api_error(
                http_status::bad_request, "invalid-request", "Invalid request body");
        }
        co_return ores::http::forwarding::respond(req, session, *parsed);
    } catch (const std::exception& e) {
        co_return http_response::api_error(http_status::bad_request, "invalid-request", e.what());
    }
}

void schedule_generation_routes::register_routes(
    std::shared_ptr<ores::http::net::router> router,
    std::shared_ptr<ores::http::openapi::endpoint_registry> registry,
    nats_client& session) {
    ORES_LOG_SEV(lg(), info) << "Registering schedule_generation routes";

    auto generate_schedules_route =
        router->post("/api/v1/trading/ops/generate_schedules")
            .summary("Generate schedules")
            .description("Forwards to the trading.v1.ops.generate_schedules operation.")
            .tags({"trading"})
            .operation_catalogue("trading", "schedule_generation", "generate_schedules")
            .auth_required()
            .body<messaging::generate_schedules_request>()
            .response<messaging::generate_schedules_response>()
            .handler([&session](const http_request& req) {
                return handle_generate_schedules(req, session);
            });
    const auto generate_schedules_built = generate_schedules_route.build();
    router->add_route(generate_schedules_built);
    registry->register_route(generate_schedules_built);

    ORES_LOG_SEV(lg(), info) << "schedule_generation routes registered: " << 1 << " endpoint(s)";
}

}
