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
#ifndef ORES_HTTP_API_TESTS_ASSISTANT_LLAMA_STUB_HPP
#define ORES_HTTP_API_TESTS_ASSISTANT_LLAMA_STUB_HPP

#include "ores.http.api/assistant/llama.hpp"
#include <boost/asio/co_spawn.hpp>
#include <boost/asio/io_context.hpp>
#include <boost/asio/ip/tcp.hpp>
#include <boost/asio/use_awaitable.hpp>
#include <boost/asio/use_future.hpp>
#include <boost/asio/write.hpp>
#include <boost/beast/core.hpp>
#include <boost/beast/http.hpp>
#include <boost/json.hpp>
#include <algorithm>
#include <atomic>
#include <chrono>
#include <format>
#include <mutex>
#include <optional>
#include <span>
#include <string>
#include <string_view>
#include <thread>
#include <vector>

namespace ores::http::assistant::tests {

namespace asio = boost::asio;
namespace beast = boost::beast;
namespace bhttp = beast::http;
using tcp = asio::ip::tcp;
using namespace std::chrono_literals;

class llama_stub final {
public:
    enum class mode { ready, loading, slow, huge_error, endless_line };

    explicit llama_stub(mode m,
                        std::vector<std::string> pieces = {},
                        std::vector<std::string> thoughts = {})
        : mode_(m)
        , pieces_(std::move(pieces))
        , thoughts_(std::move(thoughts))
        , acceptor_(io_, tcp::endpoint(asio::ip::make_address("127.0.0.1"), 0)) {
        thread_ = std::thread([this] { serve(); });
    }
    ~llama_stub() {
        stopping_ = true;
        beast::error_code ignored;
        tcp::socket poke(io_);
        poke.connect(acceptor_.local_endpoint(), ignored);
        thread_.join();
    }
    llama_stub(const llama_stub&) = delete;
    llama_stub& operator=(const llama_stub&) = delete;

    assistant::settings settings() const {
        assistant::settings s;
        s.port = acceptor_.local_endpoint().port();
        s.model = "/models/qwen.gguf";
        return s;
    }
    std::string last_body() {
        const std::lock_guard lock(mutex_);
        return last_body_;
    }
    unsigned health_checks() const {
        return health_checks_;
    }
    bool cut_short() const {
        return cut_short_;
    }

private:
    static std::string delta_of(std::string_view member, const std::string& text) {
        boost::json::object delta;
        delta[member] = text;
        boost::json::array choices;
        choices.push_back(boost::json::object{{"delta", std::move(delta)}});
        return boost::json::serialize(boost::json::object{{"choices", std::move(choices)}});
    }

    void serve() {
        while (!stopping_) {
            tcp::socket socket(io_);
            beast::error_code ec;
            acceptor_.accept(socket, ec);
            if (ec || stopping_)
                return;
            beast::flat_buffer buffer;
            bhttp::request<bhttp::string_body> request;
            bhttp::read(socket, buffer, request, ec);
            if (ec)
                continue;
            if (request.target() == "/health") {
                ++health_checks_;
                answer_health(socket);
            } else {
                {
                    const std::lock_guard lock(mutex_);
                    last_body_ = request.body();
                }
                answer_chat(socket);
            }
            socket.shutdown(tcp::socket::shutdown_both, ec);
        }
    }
    void answer_health(tcp::socket& socket) {
        if (mode_ == mode::slow)
            std::this_thread::sleep_for(500ms);
        bhttp::response<bhttp::string_body> r{
            mode_ == mode::loading ? bhttp::status::service_unavailable : bhttp::status::ok, 11};
        r.set(bhttp::field::content_type, "application/json");
        r.body() =
            mode_ == mode::loading ?
                R"({"error":{"code":503,"message":"Loading model","type":"unavailable_error"}})" :
                R"({"status":"ok"})";
        r.prepare_payload();
        beast::error_code ec;
        bhttp::write(socket, r, ec);
    }
    void answer_chat(tcp::socket& socket) {
        beast::error_code ec;
        if (mode_ == mode::loading) {
            answer_health(socket);
            return;
        }
        if (mode_ == mode::huge_error) {
            bhttp::response<bhttp::string_body> r{bhttp::status::internal_server_error, 11};
            r.body() = std::string(200 * 1024, 'x');
            r.prepare_payload();
            bhttp::write(socket, r, ec);
            return;
        }
        const auto pause = mode_ == mode::slow ? 150ms : 20ms;
        if (mode_ == mode::slow)
            std::this_thread::sleep_for(pause);
        asio::write(
            socket,
            asio::buffer(std::string("HTTP/1.1 200 OK\r\nContent-Type: text/event-stream\r\n"
                                     "Transfer-Encoding: chunked\r\n\r\n")),
            ec);
        if (mode_ == mode::endless_line) {
            const std::string piece(64 * 1024, 'x');
            for (int i = 0; i < 24 && !ec; ++i)
                asio::write(
                    socket, asio::buffer(std::format("{:x}\r\n{}\r\n", piece.size(), piece)), ec);
            return;
        }
        std::vector<std::string> events;
        for (const auto& p : thoughts_) {
            events.push_back("data: " + delta_of("reasoning_content", p) + "\n\n");
        }
        for (const auto& p : pieces_) {
            events.push_back("data: " + delta_of("content", p) + "\n\n");
        }
        events.push_back(
            R"(data: {"choices":[{"finish_reason":"stop","delta":{}}],"timings":{"prompt_n":120,"predicted_n":12,"predicted_per_second":5.5}})"
            "\n\n");
        events.push_back(
            R"(data: {"choices":[],"usage":{"prompt_tokens":1234,"completion_tokens":56},"timings":{"prompt_n":120,"predicted_n":12,"predicted_per_second":5.5}})"
            "\n\n");
        events.push_back("data: [DONE]\n\n");
        for (const auto& e : events) {
            std::this_thread::sleep_for(pause);
            asio::write(socket, asio::buffer(std::format("{:x}\r\n{}\r\n", e.size(), e)), ec);
        }
        asio::write(socket, asio::buffer(std::string("0\r\n\r\n")), ec);
        if (ec)
            cut_short_ = true;
    }

    mode mode_;
    std::vector<std::string> pieces_;
    std::vector<std::string> thoughts_;
    asio::io_context io_;
    tcp::acceptor acceptor_;
    std::thread thread_;
    std::atomic<bool> stopping_ = false;
    std::atomic<unsigned> health_checks_ = 0;
    std::atomic<bool> cut_short_ = false;
    std::mutex mutex_;
    std::string last_body_;
};

/// A sink that keeps what a stream records, for a test to read.
class recorded_turns final : public turn_sink {
public:
    void record(turn_write w) noexcept override {
        const std::lock_guard lock(mutex_);
        writes_.push_back(std::move(w));
    }
    void wait_stored(std::chrono::milliseconds) override {}
    std::vector<turn_write> writes() const {
        const std::lock_guard lock(mutex_);
        return writes_;
    }
    /// The record that settled an exchange, once there is one.
    std::optional<turn_write> settled() const {
        const std::lock_guard lock(mutex_);
        for (const auto& w : writes_)
            if (w.end)
                return w;
        return std::nullopt;
    }
    std::size_t settlements() const {
        const std::lock_guard lock(mutex_);
        return static_cast<std::size_t>(
            std::ranges::count_if(writes_, [](const turn_write& w) { return w.end.has_value(); }));
    }

private:
    mutable std::mutex mutex_;
    std::vector<turn_write> writes_;
};

struct stream_event {
    std::string name;
    std::string data;
    bool comment = false;
};

inline std::vector<stream_event> drain(domain::awaitable_body_source& s,
                                       std::size_t piece_bytes = 7) {
    asio::io_context io;
    auto text = asio::co_spawn(
        io,
        [&]() -> asio::awaitable<std::string> {
            std::string out;
            std::vector<char> buffer(piece_bytes);
            for (;;) {
                const auto n = co_await s.read(std::span(buffer));
                if (n == 0)
                    co_return out;
                out.append(buffer.data(), n);
            }
        },
        asio::use_future);
    io.run();
    const auto all = text.get();
    std::vector<stream_event> out;
    std::size_t at = 0;
    for (auto end = all.find("\n\n"); end != std::string::npos; end = all.find("\n\n", at)) {
        const std::string_view frame(all.data() + at, end - at);
        const auto newline = frame.find('\n');
        if (frame.starts_with(':'))
            out.push_back({"", std::string(frame.substr(1)), true});
        else
            out.push_back({std::string(frame.substr(7, newline - 7)),
                           std::string(frame.substr(newline + 7)),
                           false});
        at = end + 2;
    }
    return out;
}

}

#endif
