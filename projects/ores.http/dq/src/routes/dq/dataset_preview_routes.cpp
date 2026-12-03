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
#include "ores.http/routes/dq/dataset_preview_routes.hpp"
#include "ores.dq.api/messaging/dataset_preview_protocol.hpp"
#include "ores.http.nats/forwarding.hpp"

namespace ores::http::routes::dq {

using namespace ores::logging;
using ores::http::domain::http_request;
using ores::http::domain::http_response;
using ores::nats::service::nats_client;
namespace messaging = ores::dq::messaging;

void dataset_preview_routes::register_routes(
    std::shared_ptr<ores::http::net::router> router,
    std::shared_ptr<ores::http::openapi::endpoint_registry> registry,
    nats_client& session) {
    ORES_LOG_SEV(lg(), debug) << "Registering the dataset preview route";

    auto preview_route =
        router->get("/api/v1/dq/dataset_preview")
            .summary("Preview what publishing one dataset would do")
            .description("Forwards to the dq.v1.ops.dataset_preview operation: whether a dataset "
                         "row names the code, whether its artefact type names a subject, how many "
                         "rows it has staged, and the level the carrying bundle publishes at.")
            .tags({"dq"})
            .operation_catalogue("dq", "dataset_preview", "dataset_preview_read")
            .auth_required()
            .query_param("dataset_code", "string", "", true, "The dataset to preview")
            .handler([&session](const http_request& req) { return handle_preview(req, session); });
    const auto built = preview_route.build();
    router->add_route(built);
    registry->register_route(built);
}

boost::asio::awaitable<http_response>
dataset_preview_routes::handle_preview(const http_request& req, nats_client& session) {
    try {
        messaging::dataset_preview_request msg;
        msg.dataset_code = req.get_query_param("dataset_code");
        // A preview of nothing states nothing: the operator's mistake is refused
        // here rather than answered with an empty preview.
        if (msg.dataset_code.empty()) {
            co_return http_response::api_error(ores::http::domain::http_status::bad_request,
                                               "invalid-request",
                                               "A preview names the dataset to preview.");
        }
        co_return ores::http::forwarding::respond(req, session, msg);
    } catch (const std::exception& e) {
        co_return http_response::api_error(
            ores::http::domain::http_status::bad_request, "invalid-request", e.what());
    }
}

} // namespace ores::http::routes::dq
