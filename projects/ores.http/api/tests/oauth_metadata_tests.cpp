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
#include "ores.http.api/domain/http_response.hpp"
#include "ores.http.api/net/http_server.hpp"
#include "ores.http.api/net/router.hpp"
#include "ores.http.api/oauth/metadata.hpp"
#include <boost/asio/co_spawn.hpp>
#include <boost/asio/detached.hpp>
#include <boost/asio/io_context.hpp>
#include <boost/beast/core.hpp>
#include <boost/beast/http.hpp>
#include <boost/json.hpp>
#include <catch2/catch_test_macros.hpp>
#include <chrono>
#include <memory>
#include <string>
#include <thread>

namespace {

namespace asio = boost::asio;
namespace beast = boost::beast;
namespace bhttp = beast::http;
namespace json = boost::json;
using namespace ores::http;

/*
 * The names in this file are prefixed because the component's test files share
 * one translation unit.
 */

domain::http_request oauth_request_at(const std::string& host) {
    domain::http_request req;
    req.headers["host"] = host;
    return req;
}

/// A server on a free port, running until the test drops it.
class oauth_test_server final {
public:
    oauth_test_server()
        : server_(std::make_shared<net::http_server>(io_, options())) {
        asio::co_spawn(
            io_, [this]() -> asio::awaitable<void> { co_await server_->run(); }, asio::detached);
        thread_ = std::thread([this] { io_.run(); });
        for (auto attempt = 0; attempt < 500 && port_ == 0; ++attempt) {
            port_ = server_->bound_port();
            std::this_thread::sleep_for(std::chrono::milliseconds(10));
        }
    }

    ~oauth_test_server() {
        server_->stop();
        io_.stop();
        if (thread_.joinable())
            thread_.join();
    }

    oauth_test_server(const oauth_test_server&) = delete;
    oauth_test_server& operator=(const oauth_test_server&) = delete;

    [[nodiscard]] net::http_server& server() {
        return *server_;
    }

    [[nodiscard]] bhttp::response<bhttp::string_body> get(const std::string& target) const {
        asio::io_context io;
        beast::tcp_stream stream(io);
        stream.expires_after(std::chrono::seconds(5));
        stream.connect(asio::ip::tcp::endpoint(asio::ip::make_address("127.0.0.1"), port_));
        bhttp::request<bhttp::empty_body> req{bhttp::verb::get, target, 11};
        req.set(bhttp::field::host, "ores.example");
        bhttp::write(stream, req);
        beast::flat_buffer buffer;
        bhttp::response<bhttp::string_body> res;
        bhttp::read(stream, buffer, res);
        return res;
    }

private:
    static net::http_server_options options() {
        net::http_server_options o;
        o.address = "127.0.0.1";
        o.port = 0;
        o.worker_threads = 2;
        return o;
    }

    asio::io_context io_;
    std::shared_ptr<net::http_server> server_;
    std::thread thread_;
    std::uint16_t port_{0};
};

domain::request_handler oauth_empty_answer() {
    return [](const domain::http_request&) -> asio::awaitable<domain::http_response> {
        co_return domain::http_response::json("{}");
    };
}

}

TEST_CASE("the_base_address_is_the_one_the_client_saw", "[oauth]") {
    CHECK(oauth::base_address(oauth_request_at("localhost:20401")) == "http://localhost:20401");

    auto proxied = oauth_request_at("10.0.0.7:20401");
    proxied.headers["x-forwarded-proto"] = "https";
    proxied.headers["x-forwarded-host"] = "ores.example";
    CHECK(oauth::base_address(proxied) == "https://ores.example");
}

TEST_CASE("the_resource_names_itself_and_its_one_authorization_server", "[oauth]") {
    const auto document =
        json::parse(oauth::protected_resource_metadata("https://ores.example")).as_object();

    CHECK(document.at("resource").as_string() == "https://ores.example/mcp");
    const auto& servers = document.at("authorization_servers").as_array();
    REQUIRE(servers.size() == 1);
    CHECK(servers.front().as_string() == "https://ores.example");
    CHECK(document.at("bearer_methods_supported").as_array() == json::array{"header"});
}

TEST_CASE("the_authorization_server_states_what_it_serves", "[oauth]") {
    const auto document =
        json::parse(oauth::authorization_server_metadata("https://ores.example")).as_object();

    CHECK(document.at("issuer").as_string() == "https://ores.example");
    CHECK(document.at("authorization_endpoint").as_string() ==
          "https://ores.example/oauth/authorize");
    CHECK(document.at("token_endpoint").as_string() == "https://ores.example/oauth/token");
    CHECK(document.at("response_types_supported").as_array() == json::array{"code"});
    CHECK(document.at("code_challenge_methods_supported").as_array() == json::array{"S256"});
    CHECK(document.at("token_endpoint_auth_methods_supported").as_array() == json::array{"none"});
    CHECK(document.at("client_id_metadata_document_supported").as_bool());
}

TEST_CASE("the_challenge_names_the_resource_metadata_of_the_mcp_endpoint", "[oauth]") {
    CHECK(oauth::bearer_challenge("https://ores.example") ==
          "Bearer resource_metadata="
          "\"https://ores.example/.well-known/oauth-protected-resource/mcp\"");
}

TEST_CASE("only_the_protected_resource_says_where_to_sign_in_when_it_refuses", "[oauth]") {
    oauth_test_server fixture;
    auto router = fixture.server().get_router();
    router->add_route(router->get("/resource")
                          .summary("The resource the authorization server protects")
                          .auth_required()
                          .oauth_resource()
                          .handler(oauth_empty_answer())
                          .build());
    router->add_route(router->get("/other")
                          .summary("A route that needs a session and is no such resource")
                          .auth_required()
                          .handler(oauth_empty_answer())
                          .build());

    const auto resource = fixture.get("/resource");
    CHECK(resource.result_int() == 401);
    CHECK(resource[bhttp::field::www_authenticate] ==
          "Bearer resource_metadata="
          "\"http://ores.example/.well-known/oauth-protected-resource/mcp\"");

    const auto other = fixture.get("/other");
    CHECK(other.result_int() == 401);
    CHECK(other[bhttp::field::www_authenticate].empty());
}
