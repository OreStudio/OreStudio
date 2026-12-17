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
#include "ores.http/routes/dq/dataset_rows_routes.hpp"
#include "ores.dq.api/messaging/dataset_row_protocol.hpp"
#include "ores.http.nats/forwarding.hpp"
#include "ores.utility/codec/wire_traits_fwd.hpp"
#include <optional>
#include <stdexcept>

namespace ores::http::routes::dq {

using namespace ores::logging;
using ores::http::domain::http_request;
using ores::http::domain::http_response;
using ores::nats::service::nats_client;
namespace messaging = ores::dq::messaging;

namespace {

/** The refusal a row that is not named reads, whichever way it fails. */
http_response no_row_named() {
    return http_response::api_error(ores::http::domain::http_status::bad_request,
                                    "invalid-request",
                                    "A row is named by its dataset, its table and its row_id.");
}

boost::asio::awaitable<http_response> read_row(const http_request& req, nats_client& session) {
    messaging::dataset_row_request msg;
    msg.dataset_code = req.get_query_param("dataset_code");
    msg.table_name = req.get_query_param("table_name");
    msg.row_id = req.get_query_param("row_id");

    // The row's identity is three facts, and a request holding fewer describes no
    // row: forwarded, the service would answer the table's first row and the screen
    // would show a record nobody asked for.
    if (msg.dataset_code.empty() || msg.table_name.empty() || msg.row_id.empty())
        co_return no_row_named();

    co_return ores::http::forwarding::respond(req, session, msg);
}

boost::asio::awaitable<http_response> correct_row(const http_request& req, nats_client& session) {
    std::optional<messaging::dataset_row_update_request> parsed;
    try {
        parsed =
            ores::utility::codec::wire_traits<messaging::dataset_row_update_request>::read_json(
                req.body);
    } catch (const std::exception&) {
        co_return no_row_named();
    }

    if (parsed->dataset_code.empty() || parsed->table_name.empty() || parsed->row_id.empty())
        co_return no_row_named();

    // Everything else the correction needs -- the changes, the reason, whether the
    // row is a tenant's to write -- is the service's answer, and it is stated there
    // rather than here so a screen reads one authority's words.
    co_return ores::http::forwarding::respond(req, session, *parsed);
}

}

void dataset_rows_routes::register_routes(
    std::shared_ptr<ores::http::net::router> router,
    std::shared_ptr<ores::http::openapi::endpoint_registry> registry,
    nats_client& session) {
    ORES_LOG_SEV(lg(), debug) << "Registering the dataset row routes";

    auto row_route =
        router->get("/api/v1/dq/dataset_rows")
            .summary("Read one staged row as a record")
            .description("Forwards to the dq.v1.ops.dataset_row operation: the row's values, its "
                         "version and the provenance its last correction stamped, which a page "
                         "read leaves out. The row is named by the dataset, the table the "
                         "contents read named, and the row_id that read answered.")
            .tags({"dq"})
            .operation_catalogue("dq", "dataset_rows", "dataset_rows_read")
            .auth_required()
            .query_param("dataset_code", "string", "", true, "The dataset the row belongs to")
            .query_param("table_name", "string", "", true, "The table the row is staged in")
            .query_param(
                "row_id", "string", "", true, "The row's identity, as the contents read gave it")
            .handler([&session](const http_request& req) { return read_row(req, session); });

    auto update_route =
        router->put("/api/v1/dq/dataset_rows")
            .summary("Correct one staged row")
            .description("Forwards to the dq.v1.ops.dataset_row_update operation: the columns to "
                         "change and their new values, with the reason and the commentary a "
                         "correction carries. The answer is the row as it now stands. A "
                         "correction changes the staging table alone: the target tables keep "
                         "the old value until the dataset is published again.")
            .tags({"dq"})
            .operation_catalogue("dq", "dataset_rows", "dataset_rows_write")
            .body<messaging::dataset_row_update_request>()
            .auth_required()
            .handler([&session](const http_request& req) { return correct_row(req, session); });

    const auto built_row = row_route.build();
    router->add_route(built_row);
    registry->register_route(built_row);

    const auto built_update = update_route.build();
    router->add_route(built_update);
    registry->register_route(built_update);
}

boost::asio::awaitable<http_response> dataset_rows_routes::handle_row(const http_request& req,
                                                                      nats_client& session) {
    co_return co_await read_row(req, session);
}

boost::asio::awaitable<http_response> dataset_rows_routes::handle_update(const http_request& req,
                                                                         nats_client& session) {
    co_return co_await correct_row(req, session);
}

} // namespace ores::http::routes::dq
