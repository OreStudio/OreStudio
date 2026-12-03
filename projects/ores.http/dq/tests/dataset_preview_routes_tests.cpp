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
#include "ores.http.api/domain/http_request.hpp"
#include "ores.http.api/domain/http_response.hpp"
#include "ores.http.api/net/router.hpp"
#include "ores.http.api/openapi/endpoint_registry.hpp"
#include "ores.http/routes/dq/dataset_preview_routes.hpp"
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
#include <utility>

using ores::http::domain::http_method;
using ores::http::domain::http_request;
using ores::http::domain::http_response;
using ores::http::domain::http_status;
using ores::http::routes::dq::dataset_preview_routes;
using ores::nats::service::nats_client;

namespace {

/**
 * @brief Calls the preview route over a session that answers nothing.
 *
 * The refusal this suite is about is decided before the bus is asked, so a
 * client that never connects is enough: a request that reached the wire would
 * fail here, which is itself the assertion.
 */
http_response preview_call(nats_client& session,
                           const std::vector<std::pair<std::string, std::string>>& query) {
    auto router = std::make_shared<ores::http::net::router>();
    dataset_preview_routes::register_routes(
        router, std::make_shared<ores::http::openapi::endpoint_registry>(), session);
    const auto& routes = router->routes();
    const auto found =
        std::ranges::find_if(routes, [](const auto& r) { return r.method == http_method::get; });
    REQUIRE(found != routes.end());

    http_request req;
    req.target = "/api/v1/dq/dataset_preview";
    for (const auto& [name, value] : query)
        req.query_params[name] = value;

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

TEST_CASE("the preview route refuses a request that names no dataset", "[http][dq]") {
    nats_client session;

    // The route is registered where a screen expects it, and a preview of nothing
    // is the operator's mistake rather than an empty answer.
    CHECK(preview_call(session, {}).status == http_status::bad_request);
    CHECK(preview_call(session, {{"dataset_code", ""}}).status == http_status::bad_request);
}
