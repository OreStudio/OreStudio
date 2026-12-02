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
#include "ores.http/routes/dq/publication_run_routes.hpp"
#include "ores.dq.api/messaging/publication_runs_protocol.hpp"
#include "ores.http.api/domain/http_status.hpp"
#include "ores.http.nats/forwarding.hpp"
#include <charconv>
#include <stdexcept>
#include <string>

namespace ores::http::routes::dq {

using namespace ores::logging;
using ores::http::domain::http_request;
using ores::http::domain::http_response;
using ores::nats::service::nats_client;
namespace messaging = ores::dq::messaging;

namespace {

/** The most rows one page may ask for, so a caller cannot ask for the log itself. */
constexpr int max_page_size = 500;

/**
 * @brief One page number, or the value a page falls back to.
 *
 * A number the query states and a codec cannot read is the caller's mistake, and
 * it is refused rather than silently replaced: a page that shows the first fifty
 * runs when fifty thousand were asked for would read as the whole history. Only a
 * whole number is a number, so a suffix is refused and not truncated.
 */
int page_number(const http_request& req, const std::string& name, int fallback) {
    const auto stated = req.get_query_param(name);
    if (stated.empty()) {
        return fallback;
    }
    int value = 0;
    const auto* first = stated.data();
    const auto* last = first + stated.size();
    const auto parsed = std::from_chars(first, last, value);
    if (parsed.ec != std::errc() || parsed.ptr != last)
        throw std::invalid_argument(name);
    return value;
}

boost::asio::awaitable<http_response> read_runs(const http_request& req, nats_client& session) {
    messaging::publication_runs_request msg;
    try {
        msg.limit = page_number(req, "limit", msg.limit);
        msg.offset = page_number(req, "offset", msg.offset);
        msg.instance_id = req.get_query_param("instance_id");
    } catch (const std::exception&) {
        co_return http_response::api_error(ores::http::domain::http_status::bad_request,
                                           "invalid-request",
                                           "A page states a limit and an offset as whole numbers.");
    }
    if (msg.limit <= 0 || msg.limit > max_page_size || msg.offset < 0) {
        co_return http_response::api_error(ores::http::domain::http_status::bad_request,
                                           "invalid-request",
                                           "A page states a limit between one and five hundred, "
                                           "and an offset of zero or more.");
    }
    co_return ores::http::forwarding::respond(req, session, msg);
}

}

void publication_run_routes::register_routes(
    std::shared_ptr<ores::http::net::router> router,
    std::shared_ptr<ores::http::openapi::endpoint_registry> registry,
    nats_client& session) {
    ORES_LOG_SEV(lg(), debug) << "Registering the publication runs route";

    auto runs_route =
        router->get("/api/v1/dq/publication_runs")
            .summary("Read the runs a tenant's publication log holds")
            .description("Forwards to the dq.v1.ops.publication_runs operation: the log's rows "
                         "grouped by the instance that names each run, newest first, with the "
                         "four counts summed over the datasets each run dispatched. A row that "
                         "names no instance is not a run and is left out.")
            .tags({"dq"})
            .operation_catalogue("dq", "publication_runs", "publication_runs_read")
            .auth_required()
            .query_param("limit", "integer", "50", false, "The most runs to answer")
            .query_param("offset", "integer", "0", false, "How many runs to skip")
            .query_param("instance_id",
                         "string",
                         "",
                         false,
                         "The one run to answer, or empty for a page of them")
            .handler([&session](const http_request& req) { return read_runs(req, session); });
    const auto built = runs_route.build();
    router->add_route(built);
    registry->register_route(built);
}

} // namespace ores::http::routes::dq
