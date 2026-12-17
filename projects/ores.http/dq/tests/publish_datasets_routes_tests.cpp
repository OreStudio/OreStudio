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
 * The dataset publish route, over a session that answers nothing.
 *
 * The route decides one thing before it asks the bus: whether the body names a
 * dataset at all. Everything else -- the packet the run writes where, the refusal
 * a level makes, the instance the run started -- is the service's answer and is
 * asserted where the service is.
 */
#include "ores.http.api/domain/http_request.hpp"
#include "ores.http.api/domain/http_response.hpp"
#include "ores.http.api/net/router.hpp"
#include "ores.http.api/openapi/endpoint_registry.hpp"
#include "ores.http/routes/dq/publish_datasets_routes.hpp"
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
using ores::http::routes::dq::publish_datasets_routes;
using ores::nats::service::nats_client;

namespace {

/**
 * @brief Calls the dataset publish route over a session that answers nothing.
 *
 * The refusal this suite is about is decided before the bus is asked, so a client
 * that never connects is enough: a request that reached the wire would fail here,
 * which is itself the assertion.
 */
http_response publish_dataset_call(nats_client& session,
                                   http_method method,
                                   const std::string& pattern,
                                   const http_request& req) {
    auto router = std::make_shared<ores::http::net::router>();
    publish_datasets_routes::register_routes(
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

TEST_CASE("the publish datasets route refuses a body that names no dataset", "[http][dq]") {
    nats_client session;

    // The route is registered where a screen expects it, and it answers the request
    // shape the model states.
    http_request empty;
    CHECK(publish_dataset_call(session, http_method::post, "/api/v1/dq/publish_datasets", empty)
              .status == http_status::bad_request);

    // A body that names a mode and a person but no dataset would dispatch nothing
    // while answering as though it had.
    http_request no_dataset;
    no_dataset.body = R"({"mode":"upsert","published_by":"tenant_admin"})";
    CHECK(
        publish_dataset_call(session, http_method::post, "/api/v1/dq/publish_datasets", no_dataset)
            .status == http_status::bad_request);

    // An empty list is the same absence as an empty code.
    http_request empty_ids;
    empty_ids.body = R"({"dataset_ids":[],"mode":"upsert","published_by":"tenant_admin"})";
    CHECK(publish_dataset_call(session, http_method::post, "/api/v1/dq/publish_datasets", empty_ids)
              .status == http_status::bad_request);

    // A body the codec cannot read is the caller's mistake, not a dataset that is
    // missing, and it is refused with the same status and its own words.
    http_request malformed;
    malformed.body = R"json({"dataset_code":)json";
    CHECK(publish_dataset_call(session, http_method::post, "/api/v1/dq/publish_datasets", malformed)
              .status == http_status::bad_request);
}
