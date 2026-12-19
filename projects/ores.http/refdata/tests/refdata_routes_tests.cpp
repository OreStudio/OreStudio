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
#include "ores.http/routes/refdata/refdata_routes.hpp"
#include "ores.nats/service/nats_client.hpp"
#include "test_suite.hpp"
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
using ores::http::net::router;
using ores::http::openapi::endpoint_registry;
using ores::http::routes::refdata::refdata_routes;
using ores::nats::service::nats_client;

TEST_CASE("the_catalogue_names_a_resource_that_another_component_serves", "[routes][web]") {
    nats_client session;
    auto table = std::make_shared<router>();
    refdata_routes::register_routes(
        table, std::make_shared<endpoint_registry>(), session, {[](const http_request&) {
            return std::string(R"({"key":"elsewhere"})");
        }});
    const auto& routes = table->routes();
    const auto catalogue = std::ranges::find_if(routes, [](const auto& route) {
        return route.method == http_method::get && route.pattern == "/api/refdata";
    });
    REQUIRE(catalogue != routes.end());

    const http_request req;
    boost::asio::io_context io;
    std::optional<http_response> answer;
    boost::asio::co_spawn(
        io,
        [&]() -> boost::asio::awaitable<void> { answer = co_await catalogue->handler(req); },
        boost::asio::detached);
    io.run();

    REQUIRE(answer.has_value());
    CHECK(answer->body.starts_with(R"({"resources":[{"key":)"));
    CHECK(answer->body.ends_with(R"(},{"key":"elsewhere"}]})"));
    CHECK(answer->body.find(R"("key":"currencies")") != std::string::npos);
}
