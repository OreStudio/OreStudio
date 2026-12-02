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
#include "ores.http/routes/dq/publish_bundle_routes.hpp"
#include "ores.dq.api/messaging/publish_bundle_protocol.hpp"
#include "ores.dq.api/messaging/publish_params.hpp"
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

/**
 * @brief The publish the body states, or nothing when it states no request.
 *
 * The request's own codec reads it, so this unit needs no shape of the fields the
 * verb takes: a body the codec refuses is the caller's mistake and not the
 * service's.
 */
/** The refusal a body that names no publish reads, whichever way it fails. */
http_response nothing_to_publish() {
    return http_response::api_error(ores::http::domain::http_status::bad_request,
                                    "invalid-request",
                                    "A publish names a bundle, a mode and a person.");
}

boost::asio::awaitable<http_response> publish_bundle(const http_request& req,
                                                     nats_client& session) {
    std::optional<messaging::publish_bundle_request> parsed;
    try {
        parsed = ores::utility::codec::wire_traits<messaging::publish_bundle_request>::read_json(
            req.body);
    } catch (const std::exception&) {
        co_return nothing_to_publish();
    }

    if (parsed->bundle_code.empty())
        co_return nothing_to_publish();

    // The parameters travel as their own JSON, so the request's codec reading
    // does not read them. A body that does not decode is refused rather than
    // dropped: the run would otherwise publish with defaults the caller never
    // asked for, and nothing would say so.
    if (!parsed->params_json.empty() &&
        !ores::utility::codec::json::read_expected<messaging::publish_bundle_params>(
            parsed->params_json)) {
        co_return http_response::api_error(ores::http::domain::http_status::bad_request,
                                           "invalid-request",
                                           "The publish's parameters did not decode.");
    }

    co_return ores::http::forwarding::respond(req, session, *parsed);
}

}

void publish_bundle_routes::register_routes(
    std::shared_ptr<ores::http::net::router> router,
    std::shared_ptr<ores::http::openapi::endpoint_registry> registry,
    nats_client& session) {
    ORES_LOG_SEV(lg(), debug) << "Registering the bundle publish route";

    auto publish_route =
        router->post("/api/v1/dq/publish_bundle")
            .summary("Publish a bundle")
            .description("Forwards to the dq.v1.ops.publish_bundle operation: the bundle's "
                         "members in the order its closure dispatches them, published as one "
                         "workflow the answer names. The level decides the tenant the run "
                         "writes into; a caller the level does not admit is refused in the "
                         "service's own words.")
            .tags({"dq"})
            .operation_catalogue("dq", "publish_bundle", "publish_bundle_write")
            .body<messaging::publish_bundle_request>()
            .auth_required()
            .handler([&session](const http_request& req) { return publish_bundle(req, session); });
    const auto built = publish_route.build();
    router->add_route(built);
    registry->register_route(built);
}

} // namespace ores::http::routes::dq
