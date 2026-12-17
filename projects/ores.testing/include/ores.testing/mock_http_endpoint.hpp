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
#ifndef ORES_TESTING_MOCK_HTTP_ENDPOINT_HPP
#define ORES_TESTING_MOCK_HTTP_ENDPOINT_HPP

#include <boost/asio/io_context.hpp>
#include <boost/asio/ip/address.hpp>
#include <boost/asio/ip/tcp.hpp>
#include <boost/beast/core.hpp>
#include <boost/beast/http.hpp>
#include <boost/system/error_code.hpp>
#include <atomic>
#include <cctype>
#include <cstddef>
#include <cstdint>
#include <functional>
#include <limits>
#include <map>
#include <mutex>
#include <optional>
#include <string>
#include <string_view>
#include <thread>
#include <utility>
#include <vector>

namespace ores::testing {

/**
 * @brief One value of a form-encoded string, read as RFC 6749 writes it.
 *
 * A query string and a token endpoint's body are both form encoded: a space
 * travels as =+= or as =%20=, and everything else outside the unreserved set
 * travels as a percent pair.
 */
inline std::string form_decode(std::string_view text) {
    auto hex = [](char c) -> int {
        if (c >= '0' && c <= '9')
            return c - '0';
        if (c >= 'a' && c <= 'f')
            return c - 'a' + 10;
        if (c >= 'A' && c <= 'F')
            return c - 'A' + 10;
        return -1;
    };
    std::string decoded;
    decoded.reserve(text.size());
    for (std::size_t i = 0; i < text.size(); ++i) {
        if (text[i] == '+') {
            decoded.push_back(' ');
            continue;
        }
        if (text[i] == '%' && i + 2 < text.size()) {
            const auto high = hex(text[i + 1]);
            const auto low = hex(text[i + 2]);
            if (high >= 0 && low >= 0) {
                decoded.push_back(static_cast<char>(high * 16 + low));
                i += 2;
                continue;
            }
        }
        decoded.push_back(text[i]);
    }
    return decoded;
}

/**
 * @brief One value out of a form-encoded string, or nothing when it is absent.
 */
inline std::optional<std::string> form_value(std::string_view encoded, std::string_view name) {
    while (!encoded.empty()) {
        const auto end = encoded.find('&');
        const auto pair = encoded.substr(0, end);
        const auto equals = pair.find('=');
        if (equals != std::string_view::npos && pair.substr(0, equals) == name)
            return form_decode(pair.substr(equals + 1));
        if (end == std::string_view::npos)
            break;
        encoded = encoded.substr(end + 1);
    }
    return std::nullopt;
}

/**
 * @brief What a request asked, as a route's answer sees it.
 */
struct mock_request final {
    /// =GET=, =POST= and so on, as the request states it.
    std::string method;

    /// The path and the query, unparsed.
    std::string target;

    /// The fields, by lower case name, one value per name.
    std::map<std::string, std::string, std::less<>> headers;

    /// The body, as it arrived.
    std::string body;

    /// The target without its query.
    [[nodiscard]] std::string path() const {
        const auto found = target.find('?');
        return found == std::string::npos ? target : target.substr(0, found);
    }

    /// One value of the query string.
    [[nodiscard]] std::optional<std::string> query(std::string_view name) const {
        const auto found = target.find('?');
        if (found == std::string::npos)
            return std::nullopt;
        return form_value(std::string_view(target).substr(found + 1), name);
    }

    /// One value of a form body, which is what a token endpoint is posted.
    [[nodiscard]] std::optional<std::string> form(std::string_view name) const {
        return form_value(body, name);
    }

    /// One field of the request, by name in any case.
    [[nodiscard]] std::optional<std::string> header(std::string_view name) const {
        std::string lowered;
        lowered.reserve(name.size());
        for (const auto c : name)
            lowered.push_back(static_cast<char>(std::tolower(static_cast<unsigned char>(c))));
        const auto found = headers.find(lowered);
        if (found == headers.end())
            return std::nullopt;
        return found->second;
    }
};

/**
 * @brief What a route answers with.
 */
struct mock_response final {
    /// The status line's code.
    unsigned status = 200;

    /// The =Content-Type=, which a redirect leaves empty because it has no body.
    std::string content_type = "application/json";

    /// Further fields to state, in the order given.
    std::vector<std::pair<std::string, std::string>> headers;

    /// The body, which a redirect leaves empty.
    std::string body;
};

/**
 * @brief An HTTP endpoint a test states, serves and takes down.
 *
 * It binds a loopback address, one port, and answers each request through the
 * handler whose method and path match it. The port is ephemeral unless the test
 * states one, and =base_url()= is the address to hand to whatever reads it, so
 * nothing in the test hard codes a port.
 *
 * One request is read per connection, which is what a client that opens,
 * writes, reads and closes does; a client that keeps a connection alive and
 * sends a second request on it is not served. The endpoint runs on its own
 * thread and is stopped by its destructor, so a test that holds it as a local
 * never leaks a thread, and a case that throws still takes it down.
 *
 * Routes are stated before the endpoint answers anything: the handler table is
 * read while requests arrive and is not guarded.
 */
class mock_http_endpoint final {
public:
    /// What answers one request.
    using handler = std::function<mock_response(const mock_request&)>;

    /**
     * @brief Binds @p port on loopback, and starts answering.
     *
     * @p port of zero binds an ephemeral port, which is what a test wants
     * unless it is proving something about a stated address.
     */
    explicit mock_http_endpoint(std::uint16_t port = 0)
        : acceptor_(
              io_context_,
              boost::asio::ip::tcp::endpoint(boost::asio::ip::make_address("127.0.0.1"), port)) {
        port_ = acceptor_.local_endpoint().port();
        base_url_ = "http://127.0.0.1:" + std::to_string(port_);
        thread_ = std::thread([this] { accept_loop(); });
    }

    mock_http_endpoint(const mock_http_endpoint&) = delete;
    mock_http_endpoint& operator=(const mock_http_endpoint&) = delete;

    ~mock_http_endpoint() {
        stopped_.store(true);

        /*
         * close() alone does not interrupt a synchronous accept() blocked in
         * another thread, because the syscall holds its own reference to the
         * listening socket, so the loop is woken through a real connection
         * while the acceptor is still open. The loop then leaves on stopped_
         * rather than serving this connection. The connect is unchecked on
         * purpose: it succeeds while this object holds a listening loopback
         * socket on the port it bound, and no portable call would unblock the
         * accept() if it did not.
         */
        boost::system::error_code ignored;
        boost::asio::io_context wake;
        boost::asio::ip::tcp::socket socket(wake);
        socket.connect(
            boost::asio::ip::tcp::endpoint(boost::asio::ip::make_address("127.0.0.1"), port_),
            ignored);

        if (thread_.joinable())
            thread_.join();

        acceptor_.close(ignored);
    }

    /// The address to hand to the client under test, such as =http://127.0.0.1:41234=.
    [[nodiscard]] std::string base_url() const {
        return base_url_;
    }

    /// The port the endpoint bound.
    [[nodiscard]] std::uint16_t port() const noexcept {
        return port_;
    }

    /**
     * @brief States what @p path, read with @p method, answers.
     *
     * State every route before the first request. A path stated twice is
     * answered by the first.
     */
    void on(std::string method, std::string path, handler answer) {
        routes_.push_back(route{std::move(method), std::move(path), std::move(answer)});
    }

    /// Every request the endpoint has answered, in arrival order.
    [[nodiscard]] std::vector<mock_request> requests() const {
        std::lock_guard<std::mutex> lock(mutex_);
        return requests_;
    }

    /// How many requests the endpoint has answered.
    [[nodiscard]] std::size_t request_count() const {
        std::lock_guard<std::mutex> lock(mutex_);
        return requests_.size();
    }

private:
    struct route final {
        std::string method;
        std::string path;
        handler answer;
    };

    void accept_loop() {
        while (!stopped_.load()) {
            boost::asio::ip::tcp::socket socket(io_context_);
            boost::system::error_code ec;
            acceptor_.accept(socket, ec);
            if (ec || stopped_.load())
                break;
            serve(std::move(socket));
        }
    }

    void serve(boost::asio::ip::tcp::socket socket) {
        boost::beast::flat_buffer buffer;
        boost::beast::http::request_parser<boost::beast::http::string_body> parser;
        parser.body_limit(std::numeric_limits<std::uint64_t>::max());

        boost::system::error_code ec;
        boost::beast::http::read(socket, buffer, parser, ec);
        if (ec)
            return;

        const auto& raw = parser.get();
        mock_request request;
        request.method = std::string(raw.method_string());
        request.target = std::string(raw.target());
        for (const auto& field : raw.base()) {
            auto name = std::string(field.name_string());
            for (auto& c : name)
                c = static_cast<char>(std::tolower(static_cast<unsigned char>(c)));
            request.headers.insert_or_assign(std::move(name), std::string(field.value()));
        }
        request.body = raw.body();

        {
            std::lock_guard<std::mutex> lock(mutex_);
            requests_.push_back(request);
        }

        const auto answer = dispatch(request);
        boost::beast::http::response<boost::beast::http::string_body> response;
        response.result(answer.status);
        response.version(11);
        for (const auto& [name, value] : answer.headers)
            response.set(name, value);
        if (!answer.content_type.empty())
            response.set(boost::beast::http::field::content_type, answer.content_type);
        response.body() = answer.body;
        response.keep_alive(false);
        response.prepare_payload();

        boost::beast::http::write(socket, response, ec);
        socket.shutdown(boost::asio::ip::tcp::socket::shutdown_send, ec);
    }

    mock_response dispatch(const mock_request& request) const {
        for (const auto& stated : routes_) {
            if (stated.method == request.method && stated.path == request.path())
                return stated.answer(request);
        }
        mock_response missing;
        missing.status = 404;
        missing.body = R"({"error":"not_found"})";
        return missing;
    }

    boost::asio::io_context io_context_;
    boost::asio::ip::tcp::acceptor acceptor_;
    std::thread thread_;
    std::atomic<bool> stopped_{false};
    mutable std::mutex mutex_;
    std::vector<mock_request> requests_;
    std::vector<route> routes_;
    std::uint16_t port_ = 0;
    std::string base_url_;
};

}

#endif
