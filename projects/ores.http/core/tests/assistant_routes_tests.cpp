/* -*- mode: c++; tab-width: 4; c-basic-offset: 4; indent-tabs-mode: nil -*-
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
#include "ores.http.core/routes/assistant_routes.hpp"
#include "test_suite.hpp"
#include <boost/asio/co_spawn.hpp>
#include <boost/asio/io_context.hpp>
#include <boost/asio/ip/tcp.hpp>
#include <boost/asio/use_future.hpp>
#include <catch2/catch_test_macros.hpp>
#include <catch2/matchers/catch_matchers_string.hpp>
#include <memory>
#include <span>
#include <string>
#include <vector>

namespace {

using Catch::Matchers::ContainsSubstring;
using ores::http::domain::http_request;
using ores::http::domain::http_response;
using ores::http::domain::http_status;
using ores::http::mcp::operation_catalogue;
using ores::http::server::routes::assistant_routes;

/*
 * The names in this file are prefixed because the component's test files share
 * one translation unit.
 */
std::shared_ptr<const operation_catalogue> assistant_test_catalogue() {
    ores::http::net::router r;
    const auto echo = [](const http_request&) -> boost::asio::awaitable<http_response> {
        co_return http_response::json("{}");
    };
    r.add_route(r.get("/api/v1/reference-data/currencies")
                    .entity_catalogue("refdata", "currencies", "list")
                    .summary("List the currencies")
                    .auth_required()
                    .handler(echo)
                    .build());
    r.add_route(r.get("/api/v1/reference-data/countries")
                    .entity_catalogue("refdata", "countries", "list")
                    .summary("List the countries")
                    .auth_required()
                    .handler(echo)
                    .build());
    return std::make_shared<const operation_catalogue>(r.routes());
}

/// A model server that nothing listens on, so a stream ends with a failure.
ores::http::assistant::settings assistant_test_nowhere() {
    boost::asio::io_context io;
    boost::asio::ip::tcp::acceptor a(
        io, boost::asio::ip::tcp::endpoint(boost::asio::ip::make_address("127.0.0.1"), 0));
    ores::http::assistant::settings s;
    s.port = a.local_endpoint().port();
    return s;
}

http_request assistant_test_question(std::string body,
                                     std::vector<std::string> permissions,
                                     std::string person = "person-1") {
    http_request req;
    ores::security::jwt::jwt_claims claims;
    claims.subject = std::move(person);
    claims.roles = std::move(permissions);
    req.authenticated_user = claims;
    req.body = std::move(body);
    return req;
}

std::string assistant_test_drain(const http_response& response) {
    REQUIRE(response.body_awaitable != nullptr);
    boost::asio::io_context io;
    auto text = boost::asio::co_spawn(
        io,
        [&]() -> boost::asio::awaitable<std::string> {
            std::string out;
            std::vector<char> buffer(512);
            for (;;) {
                const auto n = co_await response.body_awaitable->read(std::span(buffer));
                if (n == 0)
                    co_return out;
                out.append(buffer.data(), n);
            }
        },
        boost::asio::use_future);
    io.run();
    return text.get();
}

}

TEST_CASE("the_assistant_refuses_a_request_that_states_no_question", "[assistant_routes]") {
    assistant_routes routes(assistant_test_nowhere(), assistant_test_catalogue());

    CHECK(routes.ask(assistant_test_question("", {})).status == http_status::bad_request);
    CHECK(routes.ask(assistant_test_question(R"({"question":"  "})", {})).status ==
          http_status::bad_request);
    CHECK(
        routes
            .ask(assistant_test_question(R"({"question":")" + std::string(2001, 'a') + R"("})", {}))
            .status == http_status::bad_request);
}

TEST_CASE("the_assistant_hands_the_model_only_the_operations_the_caller_may_call",
          "[assistant_routes]") {
    assistant_routes routes(assistant_test_nowhere(), assistant_test_catalogue());
    const std::string asked = R"({"question":"How do I list the currencies?"})";

    const auto permitted = routes.ask(assistant_test_question(asked, {"refdata::currencies:read"}));
    REQUIRE(permitted.status == http_status::ok);
    CHECK(permitted.content_type == "text/event-stream");
    const auto seen = assistant_test_drain(permitted);
    CHECK_THAT(seen, ContainsSubstring(R"("tool":"list_currencies")"));
    CHECK_THAT(seen, !ContainsSubstring("list_countries"));
    CHECK_THAT(seen, ContainsSubstring("event: failure"));
    CHECK_THAT(seen, !ContainsSubstring("llama-server"));

    const auto other = assistant_test_drain(
        routes.ask(assistant_test_question(asked, {"refdata::countries:read"}, "person-2")));
    CHECK_THAT(other, !ContainsSubstring("list_currencies"));
    CHECK_THAT(other, ContainsSubstring(R"("tool":"list_countries")"));
}

TEST_CASE("a_question_past_the_last_place_is_refused_until_a_stream_ends", "[assistant_routes]") {
    assistant_routes routes(assistant_test_nowhere(), assistant_test_catalogue(), 1);
    const std::string asked = R"({"question":"How do I list the currencies?"})";

    auto first = routes.ask(assistant_test_question(asked, {}));
    REQUIRE(first.status == http_status::ok);
    CHECK(routes.ask(assistant_test_question(asked, {}, "person-2")).status ==
          http_status::service_unavailable);

    first = http_response{};
    CHECK(routes.ask(assistant_test_question(asked, {}, "person-2")).status == http_status::ok);
}

TEST_CASE("a_person_holds_one_stream_at_a_time", "[assistant_routes]") {
    assistant_routes routes(assistant_test_nowhere(), assistant_test_catalogue(), 4);
    const std::string asked = R"({"question":"How do I list the currencies?"})";

    auto first = routes.ask(assistant_test_question(asked, {}));
    REQUIRE(first.status == http_status::ok);
    CHECK(routes.ask(assistant_test_question(asked, {})).status == http_status::too_many_requests);
    CHECK(routes.ask(assistant_test_question(asked, {}, "person-2")).status == http_status::ok);

    first = http_response{};
    CHECK(routes.ask(assistant_test_question(asked, {})).status == http_status::ok);
}

TEST_CASE("only_an_administrator_is_told_where_the_model_server_is", "[assistant_routes]") {
    assistant_routes routes(assistant_test_nowhere(), assistant_test_catalogue());
    const auto told = [&](std::vector<std::string> roles) {
        // The request outlives the coroutine that reads it, as it does in a session.
        const auto request = assistant_test_question("", std::move(roles));
        boost::asio::io_context io;
        auto answer = boost::asio::co_spawn(io, routes.status(request), boost::asio::use_future);
        io.run();
        return answer.get().body;
    };

    const auto member = told({"refdata::currencies:read"});
    CHECK_THAT(member, ContainsSubstring(R"("health":"not_running")"));
    CHECK_THAT(member, ContainsSubstring(R"("start":"")"));

    CHECK_THAT(told({"TenantAdmin"}), ContainsSubstring("llama-server --model"));
}
