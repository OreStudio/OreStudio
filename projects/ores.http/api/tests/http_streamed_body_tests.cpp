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
#include "ores.http.api/domain/body_sink.hpp"
#include "ores.http.api/domain/http_response.hpp"
#include "ores.http.api/net/http_server.hpp"
#include "ores.logging/logger.hpp"
#include "ores.testing/running_under_valgrind.hpp"
#include "test_suite.hpp"
#include <boost/asio/co_spawn.hpp>
#include <boost/asio/detached.hpp>
#include <boost/asio/io_context.hpp>
#include <boost/beast/core.hpp>
#include <boost/beast/http.hpp>
#include <atomic>
#include <catch2/catch_test_macros.hpp>
#include <chrono>
#include <fstream>
#include <limits>
#include <memory>
#include <optional>
#include <sstream>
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

/**
 * @brief What a recording sink was given, and what it was asked to do with it.
 *
 * Shared with the handler, which runs on a worker, so both sides read the same
 * record once the request is answered.
 */
struct streamed_sink_record final {
    std::string bytes;
    std::size_t chunks = 0;
    /// The session thread sets these after the response, so they are atomic and
    /// the assertions wait for them rather than reading them the instant the
    /// client sees the answer.
    std::atomic<bool> finished{false};
    std::atomic<bool> published{false};
    std::atomic<bool> discarded{false};
    /// Set before the request, to make the destination refuse the first chunk.
    bool refuse_chunks = false;
    /// Set before the request, to make the bytes fail to complete.
    bool refuse_finish = false;
};

/**
 * @brief A sink that keeps everything and records what happened to it.
 */
class streamed_recording_sink final : public body_sink {
public:
    explicit streamed_recording_sink(std::shared_ptr<streamed_sink_record> record)
        : record_(std::move(record)) {}

protected:
    bool consume_chunk(std::string_view chunk) override {
        if (record_->refuse_chunks)
            return false;
        record_->bytes.append(chunk);
        ++record_->chunks;
        return true;
    }

    bool finish_body() override {
        record_->finished = true;
        return !record_->refuse_finish;
    }

    bool publish_chunk() override {
        record_->published = true;
        return true;
    }

    void discard() noexcept override {
        record_->discarded.store(true);
    }

private:
    std::shared_ptr<streamed_sink_record> record_;
};

/**
 * @brief A server on a free port that runs until the test stops it.
 */
class streaming_fixture final {
public:
    explicit streaming_fixture(const http_server_options& options)
        : server_(std::make_shared<http_server>(io_, options)) {
        asio::co_spawn(
            io_, [this]() -> asio::awaitable<void> { co_await server_->run(); }, asio::detached);
        thread_ = std::thread([this] { io_.run(); });

        for (auto attempt = 0; attempt < 500 && port_ == 0; ++attempt) {
            port_ = server_->bound_port();
            std::this_thread::sleep_for(std::chrono::milliseconds(10));
        }
    }

    ~streaming_fixture() {
        server_->stop();
        io_.stop();
        if (thread_.joinable())
            thread_.join();
    }

    streaming_fixture(const streaming_fixture&) = delete;
    streaming_fixture& operator=(const streaming_fixture&) = delete;

    [[nodiscard]] http_server& server() {
        return *server_;
    }

    [[nodiscard]] std::uint16_t port() const {
        return port_;
    }

private:
    asio::io_context io_;
    std::shared_ptr<http_server> server_;
    std::thread thread_;
    std::uint16_t port_{0};
};

/**
 * @brief Posts a body and returns the response, or nothing when none arrived.
 */
std::optional<http::response<http::string_body>> post_streamed(std::uint16_t port,
                                                               const std::string& target,
                                                               const std::string& body,
                                                               std::chrono::milliseconds budget) {
    asio::io_context io;
    beast::tcp_stream stream(io);
    beast::error_code ec;
    stream.expires_after(budget);

    const auto address = asio::ip::make_address("127.0.0.1", ec);
    if (ec)
        return std::nullopt;
    stream.connect(asio::ip::tcp::endpoint(address, port), ec);
    if (ec)
        return std::nullopt;

    http::request<http::string_body> req{http::verb::post, target, 11};
    req.set(http::field::host, "127.0.0.1");
    req.body() = body;
    req.prepare_payload();
    http::write(stream, req, ec);
    if (ec)
        return std::nullopt;

    beast::flat_buffer buffer;
    http::response<http::string_body> res;
    http::read(stream, buffer, res, ec);
    if (ec)
        return std::nullopt;

    stream.socket().shutdown(asio::ip::tcp::socket::shutdown_both, ec);
    return res;
}

/**
 * @brief Posts a chunked body in pieces, so the limit trips after some are taken.
 *
 * The frames are written by hand because Beast sends a string body as one chunk,
 * and a single chunk past the limit is refused by its header before any of it is
 * taken, which is a different case.
 */
std::optional<http::response<http::string_body>>
post_chunked_in_pieces(std::uint16_t port,
                       const std::string& target,
                       std::size_t total,
                       std::size_t piece,
                       std::chrono::milliseconds budget) {
    asio::io_context io;
    beast::tcp_stream stream(io);
    beast::error_code ec;
    stream.expires_after(budget);

    const auto address = asio::ip::make_address("127.0.0.1", ec);
    if (ec)
        return std::nullopt;
    stream.connect(asio::ip::tcp::endpoint(address, port), ec);
    if (ec)
        return std::nullopt;

    auto request =
        "POST " + target + " HTTP/1.1\r\nHost: 127.0.0.1\r\nTransfer-Encoding: chunked\r\n\r\n";
    const auto payload = std::string(piece, 'x');
    for (auto written = std::size_t{0}; written < total; written += piece) {
        std::ostringstream size;
        size << std::hex << piece << "\r\n";
        request += size.str() + payload + "\r\n";
    }
    request += "0\r\n\r\n";

    asio::write(stream, asio::buffer(request), ec);
    // A refusal closes the connection while the frames are still arriving, and the
    // answer is what matters, so a failed write is not the end of the test.
    ec = {};

    beast::flat_buffer buffer;
    http::response<http::string_body> res;
    http::read(stream, buffer, res, ec);
    if (ec)
        return std::nullopt;

    stream.socket().shutdown(asio::ip::tcp::socket::shutdown_both, ec);
    return res;
}

/**
 * @brief What became of a connection that declared a body and then went quiet.
 */
enum class stall_outcome { closed, answered, held };

/**
 * @brief Sends headers that declare a body, sends none of it, and reads.
 *
 * The server must close the connection on its own deadline rather than hold it.
 * A read that times out means the server was still waiting, which is the failure.
 */
stall_outcome
stall_after_headers(std::uint16_t port, std::uint64_t declared, std::chrono::milliseconds wait) {
    asio::io_context io;
    beast::tcp_stream stream(io);
    beast::error_code ec;
    stream.expires_after(wait);

    const auto address = asio::ip::make_address("127.0.0.1", ec);
    if (ec)
        return stall_outcome::held;
    stream.connect(asio::ip::tcp::endpoint(address, port), ec);
    if (ec)
        return stall_outcome::held;

    const auto head =
        "POST /stream HTTP/1.1\r\nHost: 127.0.0.1\r\nContent-Length: " + std::to_string(declared) +
        "\r\n\r\n";
    asio::write(stream, asio::buffer(head), ec);
    if (ec)
        return stall_outcome::held;

    beast::flat_buffer buffer;
    http::response<http::string_body> res;
    http::read(stream, buffer, res, ec);
    if (!ec)
        return stall_outcome::answered;
    if (ec == beast::error::timeout)
        return stall_outcome::held;
    return stall_outcome::closed;
}

/**
 * @brief A sink that only counts, so a test can stream a large body without keeping it.
 */
class streamed_counting_sink final : public body_sink {
public:
    explicit streamed_counting_sink(std::shared_ptr<std::uint64_t> total)
        : total_(std::move(total)) {}

protected:
    bool consume_chunk(std::string_view chunk) override {
        *total_ += chunk.size();
        return true;
    }

    bool finish_body() override {
        return true;
    }

    bool publish_chunk() override {
        return true;
    }

    void discard() noexcept override {}

private:
    std::shared_ptr<std::uint64_t> total_;
};

/**
 * @brief This process's resident memory, in kilobytes.
 *
 * Nothing when the process cannot read it, which is a failure of the measurement
 * and not a memory of zero: an unreadable value must not read as a pass.
 */
std::optional<std::size_t> resident_kb() {
    std::ifstream status("/proc/self/status");
    std::string key;
    while (status >> key) {
        if (key == "VmRSS:") {
            std::size_t kb = 0;
            if (status >> kb)
                return kb;
            return std::nullopt;
        }
        status.ignore(std::numeric_limits<std::streamsize>::max(), '\n');
    }
    return std::nullopt;
}

/**
 * @brief A sink that counts what the base class tells it to do.
 */
class streamed_counting_states final : public body_sink {
public:
    int consumed = 0;
    int finished = 0;
    int published = 0;
    int discarded = 0;

protected:
    bool consume_chunk(std::string_view) override {
        ++consumed;
        return true;
    }

    bool finish_body() override {
        ++finished;
        return true;
    }

    bool publish_chunk() override {
        ++published;
        return true;
    }

    void discard() noexcept override {
        ++discarded;
    }
};

/**
 * @brief Sends two streamed requests one after the other on one connection.
 */
std::vector<unsigned> post_twice_on_one_connection(std::uint16_t port,
                                                   const std::string& target,
                                                   const std::string& body,
                                                   std::chrono::milliseconds budget) {
    std::vector<unsigned> statuses;
    asio::io_context io;
    beast::tcp_stream stream(io);
    beast::error_code ec;
    stream.expires_after(budget);

    const auto address = asio::ip::make_address("127.0.0.1", ec);
    if (ec)
        return statuses;
    stream.connect(asio::ip::tcp::endpoint(address, port), ec);
    if (ec)
        return statuses;

    for (auto round = 0; round < 2; ++round) {
        http::request<http::string_body> req{http::verb::post, target, 11};
        req.set(http::field::host, "127.0.0.1");
        req.keep_alive(true);
        req.body() = body;
        req.prepare_payload();
        http::write(stream, req, ec);
        if (ec)
            return statuses;

        beast::flat_buffer buffer;
        http::response<http::string_body> res;
        http::read(stream, buffer, res, ec);
        if (ec)
            return statuses;
        statuses.push_back(res.result_int());
    }

    stream.socket().shutdown(asio::ip::tcp::socket::shutdown_both, ec);
    return statuses;
}

/**
 * @brief Asks to send a body, waits for the interim answer, then sends it.
 */
std::optional<http::response<http::string_body>>
post_after_continue(std::uint16_t port,
                    const std::string& target,
                    const std::string& body,
                    std::chrono::milliseconds budget) {
    asio::io_context io;
    beast::tcp_stream stream(io);
    beast::error_code ec;
    stream.expires_after(budget);

    const auto address = asio::ip::make_address("127.0.0.1", ec);
    if (ec)
        return std::nullopt;
    stream.connect(asio::ip::tcp::endpoint(address, port), ec);
    if (ec)
        return std::nullopt;

    const auto head = "POST " + target + " HTTP/1.1\r\nHost: 127.0.0.1\r\nContent-Length: " +
                      std::to_string(body.size()) + "\r\nExpect: 100-continue\r\n\r\n";
    asio::write(stream, asio::buffer(head), ec);
    if (ec)
        return std::nullopt;

    auto interim = std::string(64, '\0');
    const auto read = stream.read_some(asio::buffer(interim), ec);
    if (ec)
        return std::nullopt;
    interim.resize(read);
    if (interim.rfind("HTTP/1.1 100 Continue", 0) != 0)
        return std::nullopt;

    asio::write(stream, asio::buffer(body), ec);
    if (ec)
        return std::nullopt;

    beast::flat_buffer buffer;
    http::response<http::string_body> res;
    http::read(stream, buffer, res, ec);
    if (ec)
        return std::nullopt;

    stream.socket().shutdown(asio::ip::tcp::socket::shutdown_both, ec);
    return res;
}

/**
 * @brief A response body held in memory, read back a piece at a time.
 */
class streamed_buffer_source final : public body_source {
public:
    streamed_buffer_source(std::string bytes, bool states_length)
        : bytes_(std::move(bytes))
        , states_length_(states_length) {}

    [[nodiscard]] std::optional<std::uint64_t> size() const override {
        if (!states_length_)
            return std::nullopt;
        return bytes_.size();
    }

    std::size_t read(std::span<char> into) override {
        if (offset_ >= bytes_.size())
            return 0;
        const auto take = std::min(into.size(), bytes_.size() - offset_);
        std::copy_n(bytes_.data() + offset_, take, into.data());
        offset_ += take;
        return take;
    }

private:
    std::string bytes_;
    bool states_length_;
    std::size_t offset_ = 0;
};

/**
 * @brief A source whose next piece is not ready yet.
 *
 * It gives its pieces in order, waiting between them, and records the waits so a
 * case can prove that the wait suspended the response and not the thread.
 */
class streamed_waiting_source final : public awaitable_body_source {
public:
    streamed_waiting_source(std::vector<std::string> pieces,
                            std::chrono::milliseconds wait,
                            bool states_length = true,
                            bool fail_after_first = false)
        : pieces_(std::move(pieces))
        , wait_(wait)
        , states_length_(states_length)
        , fail_after_first_(fail_after_first) {
        for (const auto& piece : pieces_)
            total_ += piece.size();
    }

    [[nodiscard]] std::optional<std::uint64_t> size() const override {
        if (!states_length_)
            return std::nullopt;
        return total_;
    }

    asio::awaitable<std::size_t> read(std::span<char> into) override {
        // The wait is before every piece, the first included, so a case can hold
        // a whole response open and prove the thread went on serving.
        {
            asio::steady_timer timer(co_await asio::this_coro::executor);
            timer.expires_after(wait_);
            co_await timer.async_wait(asio::use_awaitable);
        }
        if (fail_after_first_ && index_ == 1)
            throw std::runtime_error("the source cannot produce what it promised");
        if (index_ >= pieces_.size())
            co_return 0;
        const auto& piece = pieces_[index_++];
        const auto take = std::min(into.size(), piece.size());
        std::copy_n(piece.data(), take, into.data());
        co_return take;
    }

private:
    std::vector<std::string> pieces_;
    std::chrono::milliseconds wait_;
    bool states_length_;
    bool fail_after_first_;
    std::size_t total_ = 0;
    std::size_t index_ = 0;
};

/**
 * @brief A source that gives some bytes and then cannot give the rest.
 */
class streamed_failing_source final : public body_source {
public:
    [[nodiscard]] std::optional<std::uint64_t> size() const override {
        return 1024 * 1024;
    }

    std::size_t read(std::span<char> into) override {
        if (served_)
            throw std::runtime_error("the source cannot produce what it promised");
        served_ = true;
        const auto take = std::min<std::size_t>(into.size(), 1024);
        std::fill_n(into.data(), take, 'x');
        return take;
    }

private:
    bool served_ = false;
};

/**
 * @brief Fetches a path and returns the answer, or nothing when none arrived.
 */
std::optional<http::response<http::string_body>>
fetch_streamed(std::uint16_t port, const std::string& target, std::chrono::milliseconds budget) {
    asio::io_context io;
    beast::tcp_stream stream(io);
    beast::error_code ec;
    stream.expires_after(budget);

    const auto address = asio::ip::make_address("127.0.0.1", ec);
    if (ec)
        return std::nullopt;
    stream.connect(asio::ip::tcp::endpoint(address, port), ec);
    if (ec)
        return std::nullopt;

    http::request<http::string_body> req{http::verb::get, target, 11};
    req.set(http::field::host, "127.0.0.1");
    http::write(stream, req, ec);
    if (ec)
        return std::nullopt;

    beast::flat_buffer buffer;
    http::response<http::string_body> res;
    http::read(stream, buffer, res, ec);
    if (ec)
        return std::nullopt;

    stream.socket().shutdown(asio::ip::tcp::socket::shutdown_both, ec);
    return res;
}

/**
 * @brief Watches this process's resident memory while something runs.
 */
class resident_watch final {
public:
    explicit resident_watch(std::chrono::milliseconds interval) {
        thread_ = std::thread([this, interval] {
            while (!stopped_.load()) {
                if (const auto now = resident_kb(); now.has_value()) {
                    auto peak = peak_kb_.load();
                    while (*now > peak && !peak_kb_.compare_exchange_weak(peak, *now)) {
                    }
                }
                std::this_thread::sleep_for(interval);
            }
        });
    }

    ~resident_watch() {
        stopped_.store(true);
        if (thread_.joinable())
            thread_.join();
    }

    resident_watch(const resident_watch&) = delete;
    resident_watch& operator=(const resident_watch&) = delete;

    [[nodiscard]] std::size_t peak_kb() const {
        return peak_kb_.load();
    }

private:
    std::atomic<bool> stopped_{false};
    std::atomic<std::size_t> peak_kb_{0};
    std::thread thread_;
};

/**
 * @brief Sends a body in many chunked frames without ever holding it.
 */
std::optional<http::response<http::string_body>>
post_many_chunks(std::uint16_t port,
                 const std::string& target,
                 std::uint64_t total,
                 std::size_t piece,
                 std::chrono::milliseconds budget) {
    asio::io_context io;
    beast::tcp_stream stream(io);
    beast::error_code ec;
    stream.expires_after(budget);

    const auto address = asio::ip::make_address("127.0.0.1", ec);
    if (ec)
        return std::nullopt;
    stream.connect(asio::ip::tcp::endpoint(address, port), ec);
    if (ec)
        return std::nullopt;

    const auto head =
        "POST " + target + " HTTP/1.1\r\nHost: 127.0.0.1\r\nTransfer-Encoding: chunked\r\n\r\n";
    asio::write(stream, asio::buffer(head), ec);
    if (ec)
        return std::nullopt;

    std::ostringstream size;
    size << std::hex << piece;
    auto frame = size.str() + "\r\n" + std::string(piece, 'x') + "\r\n";
    for (std::uint64_t sent = 0; sent < total; sent += piece) {
        asio::write(stream, asio::buffer(frame), ec);
        if (ec)
            return std::nullopt;
    }

    const auto last = std::string("0\r\n\r\n");
    asio::write(stream, asio::buffer(last), ec);
    if (ec)
        return std::nullopt;

    beast::flat_buffer buffer;
    http::response<http::string_body> res;
    http::read(stream, buffer, res, ec);
    if (ec)
        return std::nullopt;

    stream.socket().shutdown(asio::ip::tcp::socket::shutdown_both, ec);
    return res;
}

/**
 * @brief Waits for a flag the session sets after it has answered.
 */
bool wait_until(const std::atomic<bool>& flag, std::chrono::milliseconds budget) {
    const auto deadline = std::chrono::steady_clock::now() + budget;
    while (!flag.load() && std::chrono::steady_clock::now() < deadline)
        std::this_thread::sleep_for(std::chrono::milliseconds(2));
    return flag.load();
}

/// A handler that publishes the sink and reports what it received.
request_handler streamed_echo(const std::shared_ptr<streamed_sink_record>& record) {
    return [record](const http_request& req) -> asio::awaitable<http_response> {
        if (req.sink == nullptr)
            co_return http_response::error(http_status::internal_server_error,
                                           "The route has no sink.");
        if (!req.sink->publish())
            co_return http_response::error(http_status::internal_server_error,
                                           "The bytes could not be published.");
        co_return http_response::json(R"({"bytes":)" + std::to_string(req.body_bytes) +
                                      R"(,"chunks":)" + std::to_string(record->chunks) + "}");
    };
}

}

TEST_CASE("a_route_with_a_sink_receives_the_body_in_chunks", "[http_streamed_body]") {
    auto lg(make_logger(test_suite));
    ORES_LOG_SEV(lg, info) << "Testing that a streamed body reaches its sink whole";

    http_server_options options;
    options.address = "127.0.0.1";
    options.port = 0;
    options.worker_threads = 2;

    auto record = std::make_shared<streamed_sink_record>();
    streaming_fixture fixture(options);
    auto router = fixture.server().get_router();
    router->add_route(router->post("/stream")
                          .summary("Take a streamed body")
                          .auth_optional()
                          .max_body(1024 * 1024)
                          .sink([record](const http_request&) {
                              return std::make_unique<streamed_recording_sink>(record);
                          })
                          .handler(streamed_echo(record))
                          .build());

    const auto body = std::string(200 * 1024, 'x');
    const auto answered = post_streamed(fixture.port(), "/stream", body, std::chrono::seconds(5));

    REQUIRE(answered.has_value());
    REQUIRE(answered->result_int() == 200);
    REQUIRE(record->bytes == body);
    REQUIRE(record->bytes.size() == 200 * 1024);
    // A body larger than one chunk arrives in more than one piece.
    REQUIRE(record->chunks > 1);
    REQUIRE(record->finished.load());
    REQUIRE(record->published.load());
    REQUIRE(!record->discarded.load());
}

TEST_CASE("a_streamed_body_past_the_limit_is_refused", "[http_streamed_body]") {
    auto lg(make_logger(test_suite));
    ORES_LOG_SEV(lg, info) << "Testing that a streamed body keeps the route's limit";

    http_server_options options;
    options.address = "127.0.0.1";
    options.port = 0;
    options.worker_threads = 2;

    auto record = std::make_shared<streamed_sink_record>();
    streaming_fixture fixture(options);
    auto router = fixture.server().get_router();
    router->add_route(router->post("/stream")
                          .summary("Take a streamed body")
                          .auth_optional()
                          .max_body(1024)
                          .sink([record](const http_request&) {
                              return std::make_unique<streamed_recording_sink>(record);
                          })
                          .handler(streamed_echo(record))
                          .build());

    const auto refused =
        post_streamed(fixture.port(), "/stream", std::string(4096, 'x'), std::chrono::seconds(5));

    REQUIRE(refused.has_value());
    REQUIRE(refused->result_int() == 413);
    /*
     * The declared size is refused before a sink exists, so nothing was taken and
     * nothing has to be discarded.
     */
    REQUIRE(record->chunks == 0);
    REQUIRE(record->bytes.empty());
    REQUIRE(!record->published.load());
}

TEST_CASE("a_stream_that_runs_past_the_limit_is_refused_and_discarded", "[http_streamed_body]") {
    auto lg(make_logger(test_suite));
    ORES_LOG_SEV(lg, info) << "Testing that a chunked body past the limit is discarded";

    http_server_options options;
    options.address = "127.0.0.1";
    options.port = 0;
    options.worker_threads = 2;

    auto record = std::make_shared<streamed_sink_record>();
    streaming_fixture fixture(options);
    auto router = fixture.server().get_router();
    router->add_route(router->post("/stream")
                          .summary("Take a streamed body")
                          .auth_optional()
                          .max_body(4096)
                          .sink([record](const http_request&) {
                              return std::make_unique<streamed_recording_sink>(record);
                          })
                          .handler(streamed_echo(record))
                          .build());

    const auto refused =
        post_chunked_in_pieces(fixture.port(), "/stream", 8 * 1024, 1024, std::chrono::seconds(5));

    REQUIRE(refused.has_value());
    REQUIRE(refused->result_int() == 413);
    /*
     * The sink took the first chunks. Nothing publishes them, and the sink's
     * destructor is what discards them.
     */
    REQUIRE(record->chunks > 0);
    REQUIRE(wait_until(record->discarded, std::chrono::seconds(2)));
    REQUIRE(!record->published.load());
}

TEST_CASE("a_destination_that_refuses_a_chunk_is_answered_500", "[http_streamed_body]") {
    auto lg(make_logger(test_suite));
    ORES_LOG_SEV(lg, info) << "Testing that a sink which cannot take the bytes is a 500";

    http_server_options options;
    options.address = "127.0.0.1";
    options.port = 0;
    options.worker_threads = 2;

    auto record = std::make_shared<streamed_sink_record>();
    record->refuse_chunks = true;
    streaming_fixture fixture(options);
    auto router = fixture.server().get_router();
    router->add_route(router->post("/stream")
                          .summary("Take a streamed body")
                          .auth_optional()
                          .max_body(1024 * 1024)
                          .sink([record](const http_request&) {
                              return std::make_unique<streamed_recording_sink>(record);
                          })
                          .handler(streamed_echo(record))
                          .build());

    const auto failed =
        post_streamed(fixture.port(), "/stream", std::string(4096, 'x'), std::chrono::seconds(5));

    REQUIRE(failed.has_value());
    REQUIRE(failed->result_int() == 500);
    REQUIRE(wait_until(record->discarded, std::chrono::seconds(2)));
    REQUIRE(!record->published.load());
}

TEST_CASE("a_body_that_stops_arriving_is_closed_on_the_deadline", "[http_streamed_body]") {
    auto lg(make_logger(test_suite));
    ORES_LOG_SEV(lg, info) << "Testing that a stalled body does not hold the connection";

    http_server_options options;
    options.address = "127.0.0.1";
    options.port = 0;
    options.worker_threads = 2;
    options.request_timeout = std::chrono::seconds(1);

    auto record = std::make_shared<streamed_sink_record>();
    streaming_fixture fixture(options);
    auto router = fixture.server().get_router();
    router->add_route(router->post("/stream")
                          .summary("Take a streamed body")
                          .auth_optional()
                          .max_body(1024 * 1024)
                          .sink([record](const http_request&) {
                              return std::make_unique<streamed_recording_sink>(record);
                          })
                          .handler(streamed_echo(record))
                          .build());

    // The body is declared and never sent, so the read waits for a chunk that
    // does not come. The read budget is longer than the server's deadline, so a
    // timeout here would mean the server was still waiting.
    const auto outcome = stall_after_headers(fixture.port(), 100000, std::chrono::seconds(5));

    REQUIRE(outcome == stall_outcome::closed);
    REQUIRE(wait_until(record->discarded, std::chrono::seconds(2)));
    REQUIRE(!record->published.load());
}

TEST_CASE("bytes_that_cannot_be_completed_are_answered_500", "[http_streamed_body]") {
    auto lg(make_logger(test_suite));
    ORES_LOG_SEV(lg, info) << "Testing that a sink which cannot finish is a 500";

    http_server_options options;
    options.address = "127.0.0.1";
    options.port = 0;
    options.worker_threads = 2;

    auto record = std::make_shared<streamed_sink_record>();
    record->refuse_finish = true;
    streaming_fixture fixture(options);
    auto router = fixture.server().get_router();
    router->add_route(router->post("/stream")
                          .summary("Take a streamed body")
                          .auth_optional()
                          .max_body(1024 * 1024)
                          .sink([record](const http_request&) {
                              return std::make_unique<streamed_recording_sink>(record);
                          })
                          .handler(streamed_echo(record))
                          .build());

    const auto failed =
        post_streamed(fixture.port(), "/stream", std::string(4096, 'x'), std::chrono::seconds(5));

    REQUIRE(failed.has_value());
    REQUIRE(failed->result_int() == 500);
    REQUIRE(wait_until(record->discarded, std::chrono::seconds(2)));
    REQUIRE(!record->published.load());
}

TEST_CASE("a_256_mib_upload_does_not_grow_the_process", "[http_streamed_body][memory]") {
    auto lg(make_logger(test_suite));
    ORES_LOG_SEV(lg, info) << "Testing that a large upload costs a chunk and not itself";

#if !defined(__linux__)
    SKIP("resident memory is read from /proc, which this platform does not have");
#endif
    if (ores::testing::running_under_valgrind())
        SKIP("valgrind owns the resident set and is too slow for a 256 MiB upload");

    http_server_options options;
    options.address = "127.0.0.1";
    options.port = 0;
    options.worker_threads = 2;

    auto received = std::make_shared<std::uint64_t>(0);
    streaming_fixture fixture(options);
    auto router = fixture.server().get_router();
    router->add_route(router->post("/stream")
                          .summary("Take a large streamed body")
                          .auth_optional()
                          .max_body(256ull * 1024 * 1024)
                          .sink([received](const http_request&) {
                              return std::make_unique<streamed_counting_sink>(received);
                          })
                          .handler([](const http_request& req) -> asio::awaitable<http_response> {
                              if (req.sink == nullptr || !req.sink->publish())
                                  co_return http_response::error(
                                      http_status::internal_server_error,
                                      "The bytes could not be published.");
                              co_return http_response::json(R"({"bytes":)" +
                                                            std::to_string(req.body_bytes) + "}");
                          })
                          .build());

    constexpr std::uint64_t total = 256ull * 1024 * 1024;

    /*
     * A first, small upload allocates the client's frame, the session's chunk and
     * the allocator's arenas. Measuring them would credit a one-off cost to the
     * large body, so the baseline is taken after one has already run.
     */
    const auto warm_up = post_many_chunks(
        fixture.port(), "/stream", 1024 * 1024, 64 * 1024, std::chrono::seconds(30));
    REQUIRE(warm_up.has_value());
    REQUIRE(warm_up->result_int() == 200);
    *received = 0;

    const auto baseline_kb = resident_kb();
    REQUIRE(baseline_kb.has_value());

    std::optional<http::response<http::string_body>> answered;
    std::size_t peak_kb = 0;
    {
        resident_watch watch(std::chrono::milliseconds(5));
        answered =
            post_many_chunks(fixture.port(), "/stream", total, 64 * 1024, std::chrono::seconds(60));
        peak_kb = watch.peak_kb();
    }

    REQUIRE(answered.has_value());
    REQUIRE(answered->result_int() == 200);
    REQUIRE(*received == total);

    /*
     * The body is 256 MiB. If any of it were held, the resident set would move by
     * it; the bound is the chunk the session reads and the socket buffers.
     */
    INFO("resident memory: before " << *baseline_kb << " kB, peak " << peak_kb << " kB");
    REQUIRE(peak_kb < *baseline_kb + 1024);
}

TEST_CASE("a_sink_publishes_only_a_body_it_has_finished", "[http_streamed_body]") {
    auto lg(make_logger(test_suite));
    ORES_LOG_SEV(lg, info) << "Testing the sink's own order: consume, finish, publish";

    streamed_counting_states sink;

    // Nothing may be kept before the whole body has arrived.
    REQUIRE(!sink.publish());
    REQUIRE(sink.consume("the first chunk"));
    REQUIRE(!sink.publish());
    REQUIRE(sink.finish());
    REQUIRE(sink.publish());

    // Publishing twice keeps the bytes once.
    REQUIRE(sink.publish());
    REQUIRE(sink.published == 1);
    REQUIRE(sink.finished == 1);
    REQUIRE(sink.consumed == 1);

    // A published sink takes nothing more, and an abort cannot undo it.
    REQUIRE(!sink.consume("too late"));
    sink.abort();
    REQUIRE(sink.discarded == 0);
}

TEST_CASE("a_sink_that_is_never_published_is_discarded", "[http_streamed_body]") {
    auto lg(make_logger(test_suite));
    ORES_LOG_SEV(lg, info) << "Testing that an abandoned sink throws its bytes away";

    streamed_counting_states sink;
    REQUIRE(sink.consume("bytes nobody keeps"));
    REQUIRE(sink.finish());
    sink.abort();
    sink.abort();

    REQUIRE(sink.discarded == 1);
    REQUIRE(sink.published == 0);
}

TEST_CASE("two_streamed_requests_are_answered_on_one_connection", "[http_streamed_body]") {
    auto lg(make_logger(test_suite));
    ORES_LOG_SEV(lg, info) << "Testing that the stream leaves the connection usable";

    http_server_options options;
    options.address = "127.0.0.1";
    options.port = 0;
    options.worker_threads = 2;

    auto record = std::make_shared<streamed_sink_record>();
    streaming_fixture fixture(options);
    auto router = fixture.server().get_router();
    router->add_route(router->post("/stream")
                          .summary("Take a streamed body")
                          .auth_optional()
                          .max_body(1024 * 1024)
                          .sink([record](const http_request&) {
                              return std::make_unique<streamed_recording_sink>(record);
                          })
                          .handler(streamed_echo(record))
                          .build());

    const auto statuses = post_twice_on_one_connection(
        fixture.port(), "/stream", std::string(2048, 'x'), std::chrono::seconds(5));

    REQUIRE(statuses.size() == 2);
    REQUIRE(statuses[0] == 200);
    REQUIRE(statuses[1] == 200);
}

TEST_CASE("a_streamed_route_answers_expect_continue_before_the_body", "[http_streamed_body]") {
    auto lg(make_logger(test_suite));
    ORES_LOG_SEV(lg, info) << "Testing that a sink route still invites a body it will take";

    http_server_options options;
    options.address = "127.0.0.1";
    options.port = 0;
    options.worker_threads = 2;

    auto record = std::make_shared<streamed_sink_record>();
    streaming_fixture fixture(options);
    auto router = fixture.server().get_router();
    router->add_route(router->post("/stream")
                          .summary("Take a streamed body")
                          .auth_optional()
                          .max_body(1024 * 1024)
                          .sink([record](const http_request&) {
                              return std::make_unique<streamed_recording_sink>(record);
                          })
                          .handler(streamed_echo(record))
                          .build());

    const auto answered = post_after_continue(
        fixture.port(), "/stream", std::string(4096, 'x'), std::chrono::seconds(5));

    REQUIRE(answered.has_value());
    REQUIRE(answered->result_int() == 200);
    REQUIRE(record->bytes.size() == 4096);
}

TEST_CASE("a_response_reads_its_body_from_a_source", "[http_response_stream]") {
    auto lg(make_logger(test_suite));
    ORES_LOG_SEV(lg, info) << "Testing that a response body is written from a source";

    http_server_options options;
    options.address = "127.0.0.1";
    options.port = 0;
    options.worker_threads = 2;

    const auto payload = std::string(300 * 1024, 'p');

    streaming_fixture fixture(options);
    auto router = fixture.server().get_router();
    router->add_route(
        router->get("/file")
            .summary("Answer from a file")
            .auth_optional()
            .handler([payload](const http_request&) -> asio::awaitable<http_response> {
                http_response resp;
                resp.status = http_status::ok;
                resp.content_type = "application/octet-stream";
                resp.body_stream = std::make_shared<streamed_buffer_source>(payload, true);
                co_return resp;
            })
            .build());

    const auto answered = fetch_streamed(fixture.port(), "/file", std::chrono::seconds(5));

    REQUIRE(answered.has_value());
    REQUIRE(answered->result_int() == 200);
    // A source that knows its length is answered with the length, not chunked.
    REQUIRE(answered->body().size() == payload.size());
    REQUIRE(!answered->chunked());
    REQUIRE((*answered)[http::field::content_length] == std::to_string(payload.size()));
}

TEST_CASE("a_response_with_no_length_is_written_in_chunks", "[http_response_stream]") {
    auto lg(make_logger(test_suite));
    ORES_LOG_SEV(lg, info) << "Testing that a source without a length is chunked";

    http_server_options options;
    options.address = "127.0.0.1";
    options.port = 0;
    options.worker_threads = 2;

    const auto payload = std::string(200 * 1024, 'q');

    streaming_fixture fixture(options);
    auto router = fixture.server().get_router();
    router->add_route(
        router->get("/stream")
            .summary("Answer from a stream")
            .auth_optional()
            .handler([payload](const http_request&) -> asio::awaitable<http_response> {
                http_response resp;
                resp.status = http_status::ok;
                resp.content_type = "text/event-stream";
                resp.body_stream = std::make_shared<streamed_buffer_source>(payload, false);
                co_return resp;
            })
            .build());

    const auto answered = fetch_streamed(fixture.port(), "/stream", std::chrono::seconds(5));

    REQUIRE(answered.has_value());
    REQUIRE(answered->result_int() == 200);
    REQUIRE(answered->chunked());
    REQUIRE(answered->body() == payload);
}

TEST_CASE("a_source_that_fails_mid_body_closes_the_connection", "[http_response_stream]") {
    auto lg(make_logger(test_suite));
    ORES_LOG_SEV(lg, info) << "Testing that a body shorter than its length is not a hang";

    http_server_options options;
    options.address = "127.0.0.1";
    options.port = 0;
    options.worker_threads = 2;

    streaming_fixture fixture(options);
    auto router = fixture.server().get_router();
    router->add_route(router->get("/broken")
                          .summary("Answer from a source that fails")
                          .auth_optional()
                          .handler([](const http_request&) -> asio::awaitable<http_response> {
                              http_response resp;
                              resp.status = http_status::ok;
                              resp.content_type = "application/octet-stream";
                              resp.body_stream = std::make_shared<streamed_failing_source>();
                              co_return resp;
                          })
                          .build());

    const auto answered = fetch_streamed(fixture.port(), "/broken", std::chrono::seconds(5));

    // The status was already on the wire, so the client sees a short read and not
    // a whole answer to a request the server could not satisfy.
    REQUIRE(!answered.has_value());
}

TEST_CASE("an_awaitable_source_writes_its_body_and_states_its_length", "[http_response_stream]") {
    auto lg(make_logger(test_suite));
    ORES_LOG_SEV(lg, info) << "Testing that a response body is written from a source that waits";

    http_server_options options;
    options.address = "127.0.0.1";
    options.port = 0;
    options.worker_threads = 2;

    streaming_fixture fixture(options);
    auto router = fixture.server().get_router();
    router->add_route(router->get("/slow")
                          .summary("Answer from a source that waits")
                          .auth_optional()
                          .handler([](const http_request&) -> asio::awaitable<http_response> {
                              http_response resp;
                              resp.status = http_status::ok;
                              resp.content_type = "text/plain";
                              resp.body_awaitable = std::make_shared<streamed_waiting_source>(
                                  std::vector<std::string>{"alpha", "beta"},
                                  std::chrono::milliseconds(5));
                              co_return resp;
                          })
                          .build());

    const auto answered = fetch_streamed(fixture.port(), "/slow", std::chrono::seconds(5));

    REQUIRE(answered.has_value());
    REQUIRE(answered->result_int() == 200);
    REQUIRE(answered->body() == "alphabeta");
    // A source that states its length is answered with it, not chunked.
    REQUIRE(!answered->chunked());
    REQUIRE((*answered)[http::field::content_length] == "9");
}

TEST_CASE("a_source_with_no_length_is_chunked_while_it_waits", "[http_response_stream]") {
    auto lg(make_logger(test_suite));
    ORES_LOG_SEV(lg, info) << "Testing that a waiting source without a length is chunked";

    http_server_options options;
    options.address = "127.0.0.1";
    options.port = 0;
    options.worker_threads = 2;

    streaming_fixture fixture(options);
    auto router = fixture.server().get_router();
    router->add_route(
        router->get("/chunks")
            .summary("Answer in chunks from a source that waits")
            .auth_optional()
            .handler([](const http_request&) -> asio::awaitable<http_response> {
                http_response resp;
                resp.status = http_status::ok;
                resp.content_type = "text/plain";
                resp.body_awaitable = std::make_shared<streamed_waiting_source>(
                    std::vector<std::string>{"one", "two"}, std::chrono::milliseconds(5), false);
                co_return resp;
            })
            .build());

    const auto answered = fetch_streamed(fixture.port(), "/chunks", std::chrono::seconds(5));

    REQUIRE(answered.has_value());
    REQUIRE(answered->result_int() == 200);
    REQUIRE(answered->chunked());
    REQUIRE(answered->body() == "onetwo");
}

TEST_CASE("a_source_that_waits_does_not_hold_another_connection", "[http_response_stream]") {
    auto lg(make_logger(test_suite));
    ORES_LOG_SEV(lg, info) << "Testing that one waiting response does not block another";

    http_server_options options;
    options.address = "127.0.0.1";
    options.port = 0;
    // One worker thread, so a blocked loop would show: the fast request has no
    // other thread to be answered on.
    options.worker_threads = 1;

    streaming_fixture fixture(options);
    auto router = fixture.server().get_router();
    router->add_route(router->get("/waiting")
                          .summary("Answer after a wait")
                          .auth_optional()
                          .handler([](const http_request&) -> asio::awaitable<http_response> {
                              http_response resp;
                              resp.status = http_status::ok;
                              resp.content_type = "text/plain";
                              resp.body_awaitable = std::make_shared<streamed_waiting_source>(
                                  std::vector<std::string>{"late"}, std::chrono::milliseconds(400));
                              co_return resp;
                          })
                          .build());
    router->add_route(router->get("/prompt")
                          .summary("Answer at once")
                          .auth_optional()
                          .handler([](const http_request&) -> asio::awaitable<http_response> {
                              http_response resp;
                              resp.status = http_status::ok;
                              resp.content_type = "text/plain";
                              resp.body = "prompt";
                              co_return resp;
                          })
                          .build());

    std::atomic<bool> waiting_done{false};
    std::atomic<long long> waiting_finished_ms{-1};
    const auto started = std::chrono::steady_clock::now();

    std::thread slow([&] {
        const auto answered = fetch_streamed(fixture.port(), "/waiting", std::chrono::seconds(5));
        REQUIRE(answered.has_value());
        waiting_finished_ms.store(std::chrono::duration_cast<std::chrono::milliseconds>(
                                      std::chrono::steady_clock::now() - started)
                                      .count());
        waiting_done.store(true);
    });
    std::this_thread::sleep_for(std::chrono::milliseconds(50));

    const auto prompt = fetch_streamed(fixture.port(), "/prompt", std::chrono::seconds(5));
    const auto prompt_ms = std::chrono::duration_cast<std::chrono::milliseconds>(
                               std::chrono::steady_clock::now() - started)
                               .count();

    slow.join();

    REQUIRE(prompt.has_value());
    REQUIRE(prompt->body() == "prompt");
    // The prompt answer lands well before the waiting one, on the one thread that
    // would have been held by a synchronous read.
    REQUIRE(prompt_ms < 300);
    REQUIRE(waiting_done.load());
    REQUIRE(waiting_finished_ms.load() >= 400);
}

TEST_CASE("a_body_produced_for_longer_than_a_request_may_take_arrives_whole",
          "[http_response_stream]") {
    auto lg(make_logger(test_suite));
    ORES_LOG_SEV(lg, info) << "Testing that the request timeout bounds a write and not a body";

    http_server_options options;
    options.address = "127.0.0.1";
    options.port = 0;
    options.worker_threads = 2;
    options.request_timeout = std::chrono::seconds(1);

    streaming_fixture fixture(options);
    auto router = fixture.server().get_router();
    router->add_route(router->get("/long")
                          .summary("Answer for longer than a request may take")
                          .auth_optional()
                          .handler([](const http_request&) -> asio::awaitable<http_response> {
                              http_response resp;
                              resp.status = http_status::ok;
                              resp.content_type = "text/plain";
                              resp.body_awaitable = std::make_shared<streamed_waiting_source>(
                                  std::vector<std::string>{"one ", "two ", "three ", "four"},
                                  std::chrono::milliseconds(450),
                                  false);
                              co_return resp;
                          })
                          .build());

    const auto answered = fetch_streamed(fixture.port(), "/long", std::chrono::seconds(10));

    REQUIRE(answered.has_value());
    REQUIRE(answered->body() == "one two three four");
}

TEST_CASE("an_awaitable_source_that_fails_mid_body_closes_the_connection",
          "[http_response_stream]") {
    auto lg(make_logger(test_suite));
    ORES_LOG_SEV(lg, info) << "Testing that a failing awaitable source closes the connection";

    http_server_options options;
    options.address = "127.0.0.1";
    options.port = 0;
    options.worker_threads = 2;

    streaming_fixture fixture(options);
    auto router = fixture.server().get_router();
    router->add_route(router->get("/broken")
                          .summary("Answer from a source that cannot finish")
                          .auth_optional()
                          .handler([](const http_request&) -> asio::awaitable<http_response> {
                              http_response resp;
                              resp.status = http_status::ok;
                              resp.content_type = "text/plain";
                              resp.body_awaitable = std::make_shared<streamed_waiting_source>(
                                  std::vector<std::string>{"first", "second"},
                                  std::chrono::milliseconds(1),
                                  true,
                                  true);
                              co_return resp;
                          })
                          .build());

    const auto answered = fetch_streamed(fixture.port(), "/broken", std::chrono::seconds(5));

    // The headers promise ten bytes and the source cannot deliver them, so the
    // client sees a short body or a broken connection rather than a status.
    if (answered.has_value())
        REQUIRE(answered->body().size() < 10);
}

TEST_CASE("a_route_without_a_sink_still_receives_its_whole_body", "[http_streamed_body]") {
    auto lg(make_logger(test_suite));
    ORES_LOG_SEV(lg, info) << "Testing that a buffered route is untouched by the sink path";

    http_server_options options;
    options.address = "127.0.0.1";
    options.port = 0;
    options.worker_threads = 2;

    streaming_fixture fixture(options);
    auto router = fixture.server().get_router();
    router->add_route(router->post("/buffered")
                          .summary("Take a buffered body")
                          .auth_optional()
                          .handler([](const http_request& req) -> asio::awaitable<http_response> {
                              co_return http_response::json(
                                  R"({"bytes":)" + std::to_string(req.body.size()) + R"(,"sink":)" +
                                  (req.sink == nullptr ? "false" : "true") + "}");
                          })
                          .build());

    const auto answered =
        post_streamed(fixture.port(), "/buffered", std::string(4096, 'x'), std::chrono::seconds(5));

    REQUIRE(answered.has_value());
    REQUIRE(answered->result_int() == 200);
    REQUIRE(answered->body() == R"({"bytes":4096,"sink":false})");
}
