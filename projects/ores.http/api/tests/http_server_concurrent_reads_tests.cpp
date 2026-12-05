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
#include "ores.logging/logger.hpp"
#include "ores.security/jwt/jwt_authenticator.hpp"
#include "test_suite.hpp"
#include <boost/asio/co_spawn.hpp>
#include <boost/asio/detached.hpp>
#include <boost/asio/io_context.hpp>
#include <boost/beast/core.hpp>
#include <boost/beast/http.hpp>
#include <atomic>
#include <catch2/catch_test_macros.hpp>
#include <chrono>
#include <latch>
#include <memory>
#include <openssl/bio.h>
#include <openssl/evp.h>
#include <openssl/pem.h>
#include <optional>
#include <set>
#include <string>
#include <thread>
#include <vector>

using namespace ores::http::net;
using namespace ores::http::domain;
using namespace ores::logging;
namespace asio = boost::asio;
namespace beast = boost::beast;
namespace http = beast::http;

namespace {

constexpr std::string_view gateway_issuer{"ores.test"};
constexpr std::string_view gateway_audience{"ores.test"};

/**
 * @brief The RSA key pair the gateway verifies the test's tokens with.
 */
struct signing_keys final {
    std::string private_key_pem;
    std::string public_key_pem;
};

signing_keys make_signing_keys() {
    signing_keys result;

    auto* ctx = EVP_PKEY_CTX_new_id(EVP_PKEY_RSA, nullptr);
    REQUIRE(ctx != nullptr);
    REQUIRE(EVP_PKEY_keygen_init(ctx) == 1);
    REQUIRE(EVP_PKEY_CTX_set_rsa_keygen_bits(ctx, 2048) == 1);

    EVP_PKEY* key = nullptr;
    REQUIRE(EVP_PKEY_keygen(ctx, &key) == 1);
    EVP_PKEY_CTX_free(ctx);

    if (auto* bio = BIO_new(BIO_s_mem())) {
        PEM_write_bio_PrivateKey(bio, key, nullptr, nullptr, 0, nullptr, nullptr);
        char* data = nullptr;
        const auto length = BIO_get_mem_data(bio, &data);
        result.private_key_pem = std::string(data, static_cast<std::size_t>(length));
        BIO_free(bio);
    }
    if (auto* bio = BIO_new(BIO_s_mem())) {
        PEM_write_bio_PUBKEY(bio, key);
        char* data = nullptr;
        const auto length = BIO_get_mem_data(bio, &data);
        result.public_key_pem = std::string(data, static_cast<std::size_t>(length));
        BIO_free(bio);
    }

    EVP_PKEY_free(key);
    return result;
}

const signing_keys& keys() {
    static const auto made = make_signing_keys();
    return made;
}

/**
 * @brief A browser's token: one identity, presented on every read it makes.
 */
std::string browser_token() {
    auto claims = ores::security::jwt::jwt_claims::with_ttl(std::chrono::minutes(5));
    claims.subject = "00000000-0000-0000-0000-000000000001";
    claims.issuer = std::string(gateway_issuer);
    claims.audience = std::string(gateway_audience);
    claims.session_id = "00000000-0000-0000-0000-000000000002";
    claims.session_start_time = std::chrono::system_clock::now();

    const auto signer = ores::security::jwt::jwt_authenticator::create_rs256_signer(
        keys().private_key_pem, std::string(gateway_issuer), std::string(gateway_audience));

    const auto token = signer.create_token(claims);
    REQUIRE(token.has_value());
    return *token;
}

struct answer final {
    unsigned status{0};
    std::string body;
};

/**
 * @brief One connection a client makes its reads on, kept alive between them.
 */
class channel final {
public:
    explicit channel(std::uint16_t port) {
        beast::error_code ec;
        const auto address = asio::ip::make_address("127.0.0.1", ec);
        if (ec)
            return;

        stream_.connect(asio::ip::tcp::endpoint(address, port), ec);
        open_ = !ec;
    }

    [[nodiscard]] bool open() const {
        return open_;
    }

    /**
     * @brief Reads @p target as @p bearer over this connection.
     *
     * A zero status means no answer arrived inside the budget, which is what a
     * dropped read looks like from the client's side.
     */
    answer
    read(const std::string& target, const std::string& bearer, std::chrono::milliseconds budget) {
        if (!open_)
            return {};

        beast::error_code ec;
        stream_.expires_after(budget);

        http::request<http::string_body> request{http::verb::get, target, 11};
        request.set(http::field::host, "127.0.0.1");
        request.set(http::field::authorization, "Bearer " + bearer);
        http::write(stream_, request, ec);
        if (ec)
            return {};

        beast::flat_buffer buffer;
        http::response<http::string_body> response;
        http::read(stream_, buffer, response, ec);
        if (ec)
            return {};

        return answer{response.result_int(), response.body()};
    }

private:
    asio::io_context io_;
    beast::tcp_stream stream_{io_};
    bool open_{false};
};

/**
 * @brief A gateway serving one authenticated read, and counting who reached it.
 */
class read_gateway final {
public:
    static constexpr std::string_view read_path{"/api/v1/dq/datasets"};

    read_gateway()
        : options_(make_options())
        , server_(std::make_shared<http_server>(io_, options_)) {

        server_->set_verifier(std::make_shared<ores::security::jwt::jwt_authenticator>(
            ores::security::jwt::jwt_authenticator::create_rs256_verifier(
                keys().public_key_pem,
                std::string(gateway_issuer),
                std::string(gateway_audience))));

        server_->get_router()->add_route(
            server_->get_router()
                ->get(std::string(read_path))
                .summary("A collection the screen reads")
                .auth_required()
                .handler([this](const http_request&) -> asio::awaitable<http_response> {
                    const auto ticket = ++reached_;
                    co_return http_response::json(R"({"read":)" + std::to_string(ticket) + "}");
                })
                .build());

        asio::co_spawn(
            io_, [this]() -> asio::awaitable<void> { co_await server_->run(); }, asio::detached);
        thread_ = std::thread([this] { io_.run(); });

        for (auto attempt = 0; attempt < 500 && port_ == 0; ++attempt) {
            port_ = server_->bound_port();
            std::this_thread::sleep_for(std::chrono::milliseconds(10));
        }
    }

    ~read_gateway() {
        server_->stop();
        io_.stop();
        if (thread_.joinable())
            thread_.join();
    }

    read_gateway(const read_gateway&) = delete;
    read_gateway& operator=(const read_gateway&) = delete;

    [[nodiscard]] std::uint16_t port() const {
        return port_;
    }

    /// How many reads the service behind the route was asked to answer.
    [[nodiscard]] int reached() const {
        return reached_.load();
    }

private:
    static http_server_options make_options() {
        http_server_options options;
        options.address = "127.0.0.1";
        options.port = 0;
        options.worker_threads = 2;
        options.max_inflight_requests = 8;
        return options;
    }

    asio::io_context io_;
    http_server_options options_;
    std::shared_ptr<http_server> server_;
    std::thread thread_;
    std::atomic<int> reached_{0};
    std::uint16_t port_{0};
};

}

TEST_CASE("four_authenticated_reads_sent_together_all_reach_the_service",
          "[http_server][session][concurrency]") {
    auto lg(make_logger(test_suite));
    ORES_LOG_SEV(lg, info) << "Testing four reads issued at once from one session";

    read_gateway gateway;
    REQUIRE(gateway.port() != 0);

    const auto token = browser_token();
    constexpr auto readers = 4;

    std::vector<answer> answers(readers);
    std::latch start{1};
    std::latch ready{readers};
    std::vector<std::thread> clients;
    clients.reserve(readers);
    for (auto i = 0; i < readers; ++i)
        clients.emplace_back([&gateway, &answers, &start, &ready, &token, i] {
            channel connection(gateway.port());
            ready.count_down();
            start.wait();
            if (connection.open())
                answers[i] = connection.read(
                    std::string(read_gateway::read_path), token, std::chrono::seconds(5));
        });

    ready.wait();
    start.count_down();
    for (auto& client : clients)
        client.join();

    for (auto i = 0; i < readers; ++i)
        INFO("reader " << i << " was answered " << answers[i].status << ": " << answers[i].body);

    for (auto i = 0; i < readers; ++i)
        REQUIRE(answers[i].status == 200);

    // Four reads, four answers, and the service was asked four times: a read the
    // gateway dropped would leave fewer tickets here than readers.
    REQUIRE(gateway.reached() == readers);

    std::set<std::string> tickets;
    for (const auto& read : answers)
        tickets.insert(read.body);
    REQUIRE(tickets.size() == readers);
}

TEST_CASE("a_kept_alive_connection_serves_every_read_and_its_close_stops_nothing",
          "[http_server][session][keep_alive]") {
    auto lg(make_logger(test_suite));
    ORES_LOG_SEV(lg, info) << "Testing reads reused on one connection, then its close";

    read_gateway gateway;
    REQUIRE(gateway.port() != 0);

    const auto token = browser_token();
    const auto budget = std::chrono::seconds(5);

    std::vector<answer> answers;
    {
        channel connection(gateway.port());
        REQUIRE(connection.open());
        for (auto read = 0; read < 3; ++read)
            answers.push_back(connection.read(std::string(read_gateway::read_path), token, budget));
    }

    for (auto i = 0; i < 3; ++i)
        INFO("read " << i << " was answered " << answers[i].status << ": " << answers[i].body);
    for (const auto& read : answers)
        REQUIRE(read.status == 200);

    // The connection the client finished with is gone; a new one is served still.
    channel replacement(gateway.port());
    REQUIRE(replacement.open());
    const auto after = replacement.read(std::string(read_gateway::read_path), token, budget);
    INFO("the read after the close was answered " << after.status << ": " << after.body);
    REQUIRE(after.status == 200);

    REQUIRE(gateway.reached() == 4);
}
