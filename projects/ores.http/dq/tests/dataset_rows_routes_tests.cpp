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
/**
 * The two dataset row routes, driven over a session that answers nothing.
 *
 * A row is named by three facts -- its dataset, its table and its identity -- and
 * a request holding fewer describes no row. Forwarded, the service would answer
 * the table's first row and a screen would show a record nobody asked for, so the
 * route refuses before it asks the bus.
 *
 * Everything else a correction needs is the service's answer: whether the reason
 * is one the vocabulary holds, whether the row is a tenant's to write, which
 * columns the store owns. Those are asserted where the service is, and the route
 * forwards them so a screen reads one authority's words.
 */
#include "ores.http.api/domain/http_request.hpp"
#include "ores.http.api/domain/http_response.hpp"
#include "ores.http.api/net/router.hpp"
#include "ores.http.api/openapi/endpoint_registry.hpp"
#include "ores.http/routes/dq/dataset_rows_routes.hpp"
#include "ores.logging/logger.hpp"
#include "ores.nats/service/nats_client.hpp"
#include <boost/asio/co_spawn.hpp>
#include <boost/asio/detached.hpp>
#include <boost/asio/io_context.hpp>
#include <algorithm>
#include <catch2/catch_test_macros.hpp>
#include <memory>
#include <optional>
#include <string>

using ores::http::domain::http_method;
using ores::http::domain::http_request;
using ores::http::domain::http_response;
using ores::http::domain::http_status;
using ores::http::routes::dq::dataset_rows_routes;
using ores::nats::service::nats_client;

namespace {

/**
 * @brief Calls one of the dataset row routes over a session that answers nothing.
 *
 * The refusals this suite is about are decided before the bus is asked, so a client
 * that never connects is enough: a request that reached the wire would fail here,
 * which is itself the assertion.
 */
http_response row_call(nats_client& session,
                       http_method method,
                       const std::string& pattern,
                       const http_request& req) {
    auto router = std::make_shared<ores::http::net::router>();
    dataset_rows_routes::register_routes(
        router, std::make_shared<ores::http::openapi::endpoint_registry>(), session);
    const auto& routes = router->routes();
    const auto found = std::ranges::find_if(
        routes, [&](const auto& r) { return r.method == method && r.pattern == pattern; });
    REQUIRE(found != routes.end());
    std::optional<http_response> answer;
    boost::asio::io_context io;
    boost::asio::co_spawn(
        io,
        [&]() -> boost::asio::awaitable<void> { answer = co_await found->handler(req); },
        boost::asio::detached);
    io.run();
    return answer.value_or(http_response{});
}

}

TEST_CASE("the dataset row route refuses a row that is not named", "[http][dq]") {
    nats_client session;

    http_request nothing;
    CHECK(row_call(session, http_method::get, "/api/v1/dq/dataset_rows", nothing).status ==
          http_status::bad_request);

    // A dataset and a table name no row by themselves: the identity is the third
    // fact, and a read without it is not the read a screen asked for.
    http_request no_identity;
    no_identity.query_params["dataset_code"] = "refdata.currencies";
    no_identity.query_params["table_name"] = "ores_refdata_currencies_artefact_tbl";
    CHECK(row_call(session, http_method::get, "/api/v1/dq/dataset_rows", no_identity).status ==
          http_status::bad_request);
}

TEST_CASE("the row correction route refuses a body that names no row", "[http][dq]") {
    nats_client session;

    http_request empty;
    CHECK(row_call(session, http_method::put, "/api/v1/dq/dataset_rows", empty).status ==
          http_status::bad_request);

    // A body the codec cannot read is the caller's mistake, and it is refused with
    // the same status rather than forwarded as an empty correction.
    http_request malformed;
    malformed.body = R"json({"table_name":)json";
    CHECK(row_call(session, http_method::put, "/api/v1/dq/dataset_rows", malformed).status ==
          http_status::bad_request);

    // A correction naming a dataset and a table but no row would write the table's
    // first row, which is the defect the identity exists to prevent.
    http_request no_identity;
    no_identity.body = R"({"dataset_code":"refdata.currencies",)"
                       R"("table_name":"ores_refdata_currencies_artefact_tbl",)"
                       R"("changes":"{\"name\":\"Euro\"}",)"
                       R"("change_reason_code":"correction"})";
    CHECK(row_call(session, http_method::put, "/api/v1/dq/dataset_rows", no_identity).status ==
          http_status::bad_request);
}
