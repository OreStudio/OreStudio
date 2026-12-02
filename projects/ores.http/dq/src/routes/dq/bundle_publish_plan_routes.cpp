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
#include "ores.http/routes/dq/bundle_publish_plan_routes.hpp"
#include "ores.dq.api/messaging/bundle_publish_plan_protocol.hpp"
#include "ores.http.api/domain/http_status.hpp"
#include "ores.http.nats/forwarding.hpp"
#include <string>
#include <vector>

namespace ores::http::routes::dq {

using namespace ores::logging;
using ores::http::domain::http_request;
using ores::http::domain::http_response;
using ores::nats::service::nats_client;
namespace messaging = ores::dq::messaging;

namespace {

/**
 * @brief The opted-in members a query string states, as one comma-separated list.
 *
 * The router holds one value per parameter name, so the members a person opted in
 * to travel as one value rather than as a repeated parameter. A dataset code
 * holds no comma, which is what makes the list unambiguous.
 */
std::vector<std::string> split_codes(const std::string& text) {
    std::vector<std::string> codes;
    std::string::size_type start = 0;
    while (start <= text.size()) {
        const auto comma = text.find(',', start);
        const auto end = comma == std::string::npos ? text.size() : comma;
        const auto code = text.substr(start, end - start);
        if (!code.empty())
            codes.push_back(code);
        if (comma == std::string::npos)
            break;
        start = comma + 1;
    }
    return codes;
}

/**
 * @brief The plan the query states, or a refusal naming what a plan needs.
 *
 * A plan of no bundle is the roster's own answer and not a plan, so it is refused
 * here rather than asked of the service.
 */
boost::asio::awaitable<http_response> plan_bundle(const http_request& req, nats_client& session) {
    messaging::bundle_publish_plan_request msg;
    msg.bundle_code = req.get_query_param("bundle_code");
    msg.opted_in_datasets = split_codes(req.get_query_param("opted_in"));
    if (msg.bundle_code.empty()) {
        co_return http_response::api_error(ores::http::domain::http_status::bad_request,
                                           "invalid-request",
                                           "A plan names the bundle whose run to plan.");
    }
    co_return ores::http::forwarding::respond(req, session, msg);
}

}

void bundle_publish_plan_routes::register_routes(
    std::shared_ptr<ores::http::net::router> router,
    std::shared_ptr<ores::http::openapi::endpoint_registry> registry,
    nats_client& session) {
    ORES_LOG_SEV(lg(), debug) << "Registering the bundle publish plan route";

    auto plan_route =
        router->get("/api/v1/dq/bundle_publish_plan")
            .summary("Read what publishing a bundle would dispatch")
            .description("Forwards to the dq.v1.ops.bundle_publish_plan operation: the datasets "
                         "the run would dispatch, in the order the dependency closure gives them, "
                         "with the rows each has staged and the facts that say whether it can run. "
                         "A dataset the run leaves out is listed rather than dropped.")
            .tags({"dq"})
            .operation_catalogue("dq", "bundle_publish_plan", "bundle_publish_plan_read")
            .auth_required()
            .query_param("bundle_code", "string", "", true, "The bundle whose run to plan")
            .query_param("opted_in",
                         "string",
                         "",
                         false,
                         "The optional members to include, comma separated and possibly empty")
            .handler([&session](const http_request& req) { return plan_bundle(req, session); });
    const auto built = plan_route.build();
    router->add_route(built);
    registry->register_route(built);
}

} // namespace ores::http::routes::dq
