/** -*- mode: c++-ts-mode; tab-width: 4; indent-tabs-mode: nil -*-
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
#include "ores.http/routes/dq/publish_datasets_routes.hpp"
#include "ores.dq.api/messaging/publish_datasets_protocol.hpp"
#include "ores.http.api/domain/http_status.hpp"
#include "ores.http.nats/forwarding.hpp"
#include "ores.utility/codec/wire_traits_fwd.hpp"

namespace ores::http::routes::dq {

using namespace ores::logging;
using ores::http::domain::http_request;
using ores::http::domain::http_response;
using ores::nats::service::nats_client;
namespace messaging = ores::dq::messaging;

namespace {

/** The refusal a body that names no dataset reads, whichever way it fails. */
http_response no_dataset_named() {
    return http_response::api_error(ores::http::domain::http_status::bad_request,
                                    "invalid-request",
                                    "A publish names a dataset, a mode and a person.");
}

boost::asio::awaitable<http_response> publish_datasets(const http_request& req,
                                                       nats_client& session) {
    std::optional<messaging::publish_datasets_request> parsed;
    try {
        parsed =
            ores::utility::codec::wire_traits<messaging::publish_datasets_request>::read_json(
                req.body);
    } catch (const std::exception&) {
        co_return no_dataset_named();
    }

    // A publish names one dataset by code or several by id, and a body that names
    // neither would dispatch nothing while answering as though it had.
    if (parsed->dataset_code.empty() && parsed->dataset_ids.empty())
        co_return no_dataset_named();

    co_return ores::http::forwarding::respond(req, session, *parsed);
}

}

void publish_datasets_routes::register_routes(
    std::shared_ptr<ores::http::net::router> router,
    std::shared_ptr<ores::http::openapi::endpoint_registry> registry,
    nats_client& session) {
    ORES_LOG_SEV(lg(), debug) << "Registering the dataset publish route";

    auto publish_route =
        router->post("/api/v1/dq/publish_datasets")
            .summary("Publish one dataset")
            .description("Forwards to the dq.v1.ops.publish_datasets operation: the dataset's "
                         "rows written to the target tables its artefact type names, as one "
                         "workflow the answer names. The level of the bundle that carries the "
                         "dataset decides the tenant the run writes into, and a caller that "
                         "level does not admit is refused in the service's own words.")
            .tags({"dq"})
            .operation_catalogue("dq", "publish_datasets", "publish_datasets_write")
            .body<messaging::publish_datasets_request>()
            .auth_required()
            .handler(
                [&session](const http_request& req) { return publish_datasets(req, session); });
    const auto built = publish_route.build();
    router->add_route(built);
    registry->register_route(built);
}

} // namespace ores::http::routes::dq
