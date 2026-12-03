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
#include "ores.http.api/domain/http_request.hpp"
#include "ores.http.api/domain/http_response.hpp"
#include "ores.http.api/net/router.hpp"
#include "ores.http.api/openapi/endpoint_registry.hpp"
#include "ores.http/routes/dq/bundle_publish_plan_routes.hpp"
#include "ores.logging/logger.hpp"
#include "ores.nats/service/nats_client.hpp"
#include <boost/asio/co_spawn.hpp>
#include <boost/asio/detached.hpp>
#include <boost/asio/io_context.hpp>
#include <algorithm>
#include <catch2/catch_test_macros.hpp>
#include <memory>
#include <optional>

using ores::http::domain::http_method;
using ores::http::domain::http_request;
using ores::http::domain::http_response;
using ores::http::domain::http_status;
using ores::http::routes::dq::bundle_publish_plan_routes;
using ores::nats::service::nats_client;

namespace {

/**
 * @brief Calls the plan route, over a session that answers nothing.
 *
 * The refusal this suite is about is decided before the bus is asked, so a client
 * that never connects is enough: a request that reached the wire would fail here,
 * which is itself the assertion.
 */
http_response plan_call(nats_client& session, const http_request& req) {
    auto router = std::make_shared<ores::http::net::router>();
    bundle_publish_plan_routes::register_routes(
        router, std::make_shared<ores::http::openapi::endpoint_registry>(), session);
    const auto& routes = router->routes();
    const auto found = std::ranges::find_if(routes, [](const auto& r) {
        return r.method == http_method::get && r.pattern == "/api/v1/dq/bundle_publish_plan";
    });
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

TEST_CASE("the plan route refuses a request that names no bundle", "[http][dq]") {
    nats_client session;

    // A plan of no bundle is the roster's own answer, and the roster is another
    // route: this one says what it needs rather than answering a wider question.
    http_request no_bundle;
    CHECK(plan_call(session, no_bundle).status == http_status::bad_request);

    http_request empty_code;
    empty_code.query_params["bundle_code"] = "";
    CHECK(plan_call(session, empty_code).status == http_status::bad_request);
}
