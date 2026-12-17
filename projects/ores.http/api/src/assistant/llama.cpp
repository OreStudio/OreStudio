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
#include "ores.http.api/assistant/llama.hpp"
#include <boost/asio/as_tuple.hpp>
#include <boost/asio/bind_cancellation_slot.hpp>
#include <boost/asio/cancel_after.hpp>
#include <boost/asio/cancellation_signal.hpp>
#include <boost/asio/co_spawn.hpp>
#include <boost/asio/deferred.hpp>
#include <boost/asio/detached.hpp>
#include <boost/asio/experimental/channel.hpp>
#include <boost/asio/experimental/parallel_group.hpp>
#include <boost/asio/io_context.hpp>
#include <boost/asio/ip/tcp.hpp>
#include <boost/asio/steady_timer.hpp>
#include <boost/asio/this_coro.hpp>
#include <boost/asio/use_awaitable.hpp>
#include <boost/asio/use_future.hpp>
#include <boost/beast/core.hpp>
#include <boost/beast/http.hpp>
#include <boost/json.hpp>
#include <algorithm>
#include <atomic>
#include <future>
#include <tuple>
#include <utility>

namespace ores::http::assistant {

std::string_view to_string(health h) {
    switch (h) {
        case health::ready:
            return "ready";
        case health::loading:
            return "loading";
        case health::not_running:
            return "not_running";
        case health::failing:
            break;
    }
    return "failing";
}

std::string to_json(const server_status& s) {
    return boost::json::serialize(boost::json::object{{"health", to_string(s.state)},
                                                      {"model", s.model},
                                                      {"server", s.server},
                                                      {"start", s.start},
                                                      {"detail", s.detail},
                                                      {"contextTokens", s.context_tokens}});
}

namespace asio = boost::asio;
namespace beast = boost::beast;
namespace bhttp = beast::http;
using tcp = asio::ip::tcp;

namespace {

constexpr auto connect_limit = std::chrono::seconds(5);
constexpr auto write_limit = std::chrono::seconds(30);
constexpr std::uint64_t error_answer_limit = 64 * 1024;
constexpr std::size_t line_limit = 1024 * 1024;
constexpr auto silence_limit = std::chrono::seconds(600);

std::string address(const settings& s) {
    return s.host + ":" + std::to_string(s.port);
}

asio::awaitable<beast::error_code> connect(beast::tcp_stream& stream, const settings& s) {
    beast::error_code invalid;
    const auto literal = asio::ip::make_address(s.host, invalid);
    if (!invalid) {
        stream.expires_after(connect_limit);
        auto [connected] = co_await stream.async_connect(tcp::endpoint(literal, s.port),
                                                         asio::as_tuple(asio::use_awaitable));
        co_return connected;
    }
    tcp::resolver resolver(stream.get_executor());
    // A name that no server answers for would hold the question with no end.
    auto [resolved, results] = co_await resolver.async_resolve(
        s.host,
        std::to_string(s.port),
        asio::cancel_after(connect_limit, asio::as_tuple(asio::use_awaitable)));
    if (resolved)
        co_return resolved;
    stream.expires_after(connect_limit);
    auto [connected, endpoint] =
        co_await stream.async_connect(results, asio::as_tuple(asio::use_awaitable));
    co_return connected;
}

std::string said(std::string_view body) {
    boost::system::error_code unreadable;
    const auto doc = boost::json::parse(body, unreadable);
    if (!unreadable && doc.is_object())
        if (const auto* error = doc.as_object().if_contains("error"); error && error->is_object())
            if (const auto* message = error->as_object().if_contains("message");
                message && message->is_string())
                return std::string(message->as_string());
    return std::string(body.substr(0, 200));
}

std::string failure_without_server(health code) {
    switch (code) {
        case health::not_running:
            return "The assistant's model is not running.";
        case health::loading:
            return "The assistant's model is still loading; ask again in a moment.";
        case health::ready:
        case health::failing:
            break;
    }
    return "The assistant's model could not answer.";
}

asio::awaitable<server_status> check(settings s) {
    server_status out;
    out.model = file_name(s.model);
    out.server = address(s);
    out.start = start_command(s);
    out.context_tokens = s.context_tokens;
    beast::tcp_stream stream(co_await asio::this_coro::executor);
    if (const auto failed = co_await connect(stream, s)) {
        out.state = health::not_running;
        out.detail = "Nothing answers at " + out.server + ": " + failed.message() + ".";
        co_return out;
    }
    bhttp::request<bhttp::empty_body> request{bhttp::verb::get, "/health", 11};
    request.set(bhttp::field::host, out.server);
    stream.expires_after(std::chrono::seconds(2));
    auto [wrote, written] =
        co_await bhttp::async_write(stream, request, asio::as_tuple(asio::use_awaitable));
    beast::flat_buffer buffer;
    bhttp::response<bhttp::string_body> response;
    beast::error_code read;
    if (!wrote)
        std::tie(read, std::ignore) = co_await bhttp::async_read(
            stream, buffer, response, asio::as_tuple(asio::use_awaitable));
    if (wrote || read) {
        out.state = health::failing;
        out.detail = "llama-server at " + out.server +
                     " did not answer its health check: " + (wrote ? wrote : read).message() + ".";
    } else if (response.result() == bhttp::status::ok) {
        out.state = health::ready;
    } else if (response.result() == bhttp::status::service_unavailable) {
        out.state = health::loading;
        out.detail = said(response.body());
    } else {
        out.state = health::failing;
        out.detail = said(response.body());
    }
    co_return out;
}

}

std::string start_command(const settings& s) {
    return "llama-server --model " + s.model + " --host " + s.host + " --port " +
           std::to_string(s.port) + " --ctx-size " + std::to_string(s.context_tokens) +
           " --jinja --no-ui";
}

server_status status(const settings& s) {
    asio::io_context io;
    asio::cancellation_signal cancel;
    auto result =
        asio::co_spawn(io, check(s), asio::bind_cancellation_slot(cancel.slot(), asio::use_future));
    io.run_for(std::chrono::seconds(3));
    if (result.wait_for(std::chrono::seconds(0)) == std::future_status::ready)
        return result.get();
    // Let the coroutine unwind and release its resolver state before the
    // io_context dies with it.
    cancel.emit(asio::cancellation_type::terminal);
    io.restart();
    io.run_for(std::chrono::seconds(1));
    if (result.wait_for(std::chrono::seconds(0)) == std::future_status::ready) {
        try {
            static_cast<void>(result.get());
        } catch (const std::exception&) {
        }
    }
    server_status out;
    out.model = file_name(s.model);
    out.server = address(s);
    out.start = start_command(s);
    out.context_tokens = s.context_tokens;
    out.state = health::failing;
    out.detail = "llama-server at " + out.server + " did not answer within three seconds.";
    return out;
}

std::string file_name(std::string_view path) {
    const auto slash = path.find_last_of('/');
    return std::string(slash == std::string_view::npos ? path : path.substr(slash + 1));
}

asio::awaitable<server_status> status_of(settings s) {
    return check(std::move(s));
}

/// What an answer cost, as the model server reports it while it streams.
struct answer_tally final {
    std::uint32_t first_token_ms = 0;
    std::uint32_t prompt_tokens = 0;
    std::uint32_t generated_tokens = 0;
    double tokens_per_second = 0;
    std::string finish_reason;
};

/// What an answer was asked with, which its last event states or uses.
struct answer_terms final {
    std::size_t passages = 0;
    std::chrono::steady_clock::time_point asked;
    bool names_server = false;
    history_usage usage;
};

/**
 * @brief Where an exchange of a conversation is stored, and whether it was.
 * Without a sink it stores nothing, which is an answer outside a conversation.
 */
struct turn_keeper final {
    std::shared_ptr<turn_sink> sink;
    std::string tenant_id;
    std::string turn;
    std::chrono::milliseconds every{};
    std::chrono::steady_clock::time_point last;
    bool settled = false;
    std::atomic<bool> left = false;

    /// Stores what was written so far, at most once in each interval.
    void snapshot(const std::string& answer, const std::string& thought) {
        if (!sink || (answer.empty() && thought.empty()))
            return;
        const auto now = std::chrono::steady_clock::now();
        if (now - last < every)
            return;
        last = now;
        sink->record({tenant_id, turn, answer, thought, std::nullopt, {}});
    }

    void settle(turn_end how,
                const std::string& answer,
                const std::string& thought,
                std::string event_json) noexcept {
        if (!sink || settled)
            return;
        settled = true;
        // A read that the leaving client cancelled looks like a failure of
        // the model server, and is not one.
        if (left)
            sink->record({tenant_id, turn, answer, thought, turn_end::stopped, {}});
        else
            sink->record({tenant_id, turn, answer, thought, how, std::move(event_json)});
    }
};

struct answer_stream::exchange {
    exchange(const asio::any_io_executor& on,
             settings s,
             std::string chat,
             std::size_t passages_given,
             std::chrono::steady_clock::time_point asked_at,
             const answer_options& options)
        : events(on, 64)
        , stream(on)
        , server(std::move(s))
        , body(std::move(chat))
        , given{passages_given, asked_at, options.names_server, options.usage}
        , kept{.sink = options.sink,
               .tenant_id = options.tenant_id,
               .turn = options.turn,
               .every = options.snapshot_every,
               .last = asked_at} {}

    // A client that leaves cancels the exchange before it settles, and the
    // exchange is the last to know what the model had written by then.
    ~exchange() {
        settle(turn_end::stopped, {});
    }

    exchange(const exchange&) = delete;
    exchange& operator=(const exchange&) = delete;

    void settle(turn_end how, std::string event_json) noexcept {
        kept.settle(how, answer, thought, std::move(event_json));
    }

    asio::awaitable<void> run();
    asio::awaitable<void> ask();
    void take_lines();
    void finish();
    void fail(health code, std::string message);

    // Here, not in the stream that emits it: the exchange outlives that stream.
    asio::cancellation_signal leaving;
    asio::experimental::channel<void(beast::error_code, std::string)> events;
    beast::tcp_stream stream;
    beast::flat_buffer buffer;
    bhttp::response_parser<bhttp::string_body> parser;
    settings server;
    std::string body;
    answer_terms given;
    bool told_done = false;
    bool ended = false;
    std::string out;
    std::string answer;
    std::string thought;
    answer_tally tally;
    turn_keeper kept;
};

answer_stream::answer_stream(settings server,
                             retrieval found,
                             std::string passages_frame,
                             std::string question,
                             std::chrono::steady_clock::time_point asked,
                             answer_options options)
    : server_(std::move(server))
    , found_(std::move(found))
    , passages_frame_(std::move(passages_frame))
    , question_(std::move(question))
    , asked_(asked)
    , options_(std::move(options)) {}

answer_stream::~answer_stream() {
    if (exchange_) {
        exchange_->kept.left = true;
        exchange_->leaving.emit(asio::cancellation_type::terminal);
    } else if (!started_ && options_.sink)
        options_.sink->record({options_.tenant_id, options_.turn, {}, {}, turn_end::stopped, {}});
}

void answer_stream::start(const asio::any_io_executor& on) {
    out_ += passages_frame_;
    exchange_ = std::make_shared<exchange>(
        on,
        server_,
        chat_body(prompt_for(question_, found_.passages, options_.history)),
        found_.passages.size(),
        asked_,
        options_);
    asio::co_spawn(
        on,
        [x = exchange_] { return x->run(); },
        asio::bind_cancellation_slot(exchange_->leaving.slot(), asio::detached));
}

asio::awaitable<std::size_t> answer_stream::read(std::span<char> into) {
    if (!started_) {
        started_ = true;
        start(co_await asio::this_coro::executor);
    }
    while (out_.empty() && !ended_) {
        asio::steady_timer beat(co_await asio::this_coro::executor, options_.heartbeat);
        // Both results come back, so an event that arrives as the heartbeat fires is not lost.
        auto [order, closed, event, beaten] =
            co_await asio::experimental::make_parallel_group(
                exchange_->events.async_receive(asio::deferred), beat.async_wait(asio::deferred))
                .async_wait(asio::experimental::wait_for_one(), asio::use_awaitable);
        if (!closed)
            out_ += event;
        else if (closed == asio::experimental::error::channel_closed)
            ended_ = true;
        else
            out_ += ": waiting\n\n";
    }
    if (ended_)
        exchange_.reset();
    const auto n = std::min(into.size(), out_.size());
    std::copy_n(out_.data(), n, into.data());
    out_.erase(0, n);
    co_return n;
}

asio::awaitable<void> answer_stream::exchange::run() {
    co_await ask();
    while (!ended) {
        if (told_done || parser.is_done()) {
            finish();
            break;
        }
        if (!out.empty())
            co_await events.async_send(
                beast::error_code{}, std::exchange(out, {}), asio::use_awaitable);
        stream.expires_after(silence_limit);
        auto [read, bytes] = co_await bhttp::async_read_some(
            stream, buffer, parser, asio::as_tuple(asio::use_awaitable));
        take_lines();
        if (read && !ended && !told_done && !parser.is_done())
            fail(health::failing,
                 "llama-server at " + address(server) + " stopped answering: " + read.message() +
                     ".");
    }
    if (!out.empty())
        co_await events.async_send(
            beast::error_code{}, std::exchange(out, {}), asio::use_awaitable);
    events.close();
}

asio::awaitable<void> answer_stream::exchange::ask() {
    if (const auto failed = co_await connect(stream, server)) {
        fail(health::not_running,
             "llama-server is not running at " + address(server) +
                 ". Start it with: " + start_command(server));
        co_return;
    }
    bhttp::request<bhttp::string_body> request{bhttp::verb::post, "/v1/chat/completions", 11};
    request.set(bhttp::field::host, address(server));
    request.set(bhttp::field::content_type, "application/json");
    request.body() = std::move(body);
    request.prepare_payload();
    stream.expires_after(write_limit);
    auto [wrote, written] =
        co_await bhttp::async_write(stream, request, asio::as_tuple(asio::use_awaitable));
    if (wrote) {
        fail(health::failing,
             "llama-server at " + address(server) +
                 " did not take the question: " + wrote.message() + ".");
        co_return;
    }
    parser.body_limit(boost::none);
    stream.expires_after(silence_limit);
    auto [read, head_bytes] = co_await bhttp::async_read_header(
        stream, buffer, parser, asio::as_tuple(asio::use_awaitable));
    if (read) {
        fail(health::failing,
             "llama-server at " + address(server) + " did not answer: " + read.message() + ".");
        co_return;
    }
    const auto result = parser.get().result();
    if (result == bhttp::status::ok) {
        take_lines();
        co_return;
    }
    std::string what = "an error longer than ORE reads";
    // Beast holds a body with a Content-Length to the limit only as it reads
    // the header, which is read by now.
    if (parser.content_length().value_or(0) <= error_answer_limit) {
        parser.body_limit(error_answer_limit);
        stream.expires_after(write_limit);
        co_await bhttp::async_read(stream, buffer, parser, asio::as_tuple(asio::use_awaitable));
        what = said(parser.get().body());
    }
    if (result == bhttp::status::service_unavailable)
        fail(health::loading,
             "llama-server at " + address(server) + " is still loading the model (" + what +
                 "); ask again in a moment.");
    else
        fail(health::failing,
             "llama-server at " + address(server) + " answered " +
                 std::to_string(static_cast<unsigned>(result)) + ": " + what);
}

void answer_stream::exchange::take_lines() {
    auto& text = parser.get().body();
    std::size_t start = 0;
    const auto text_of = [](const boost::json::object& in, std::string_view name) {
        const auto* found = in.if_contains(name);
        return found && found->is_string() ? std::string(found->as_string()) : std::string{};
    };
    const auto count_of = [](const boost::json::object& in, std::string_view name) {
        const auto* found = in.if_contains(name);
        return found && found->is_number() ?
                   static_cast<std::uint32_t>(found->to_number<double>()) :
                   std::uint32_t{0};
    };
    for (auto end = text.find('\n', start); end != std::string::npos && !ended;
         start = end + 1, end = text.find('\n', start)) {
        std::string_view line(text.data() + start, end - start);
        if (line.ends_with('\r'))
            line.remove_suffix(1);
        if (!line.starts_with("data: "))
            continue;
        line.remove_prefix(6);
        if (line == "[DONE]") {
            told_done = true;
            continue;
        }
        boost::system::error_code unreadable;
        const auto doc = boost::json::parse(line, unreadable);
        if (unreadable || !doc.is_object())
            continue;
        const auto& root = doc.as_object();
        if (root.contains("error")) {
            fail(health::failing,
                 "llama-server at " + address(server) + " failed while answering: " + said(line));
            break;
        }
        const auto* choices = root.if_contains("choices");
        if (choices && choices->is_array() && !choices->as_array().empty() &&
            choices->as_array().front().is_object()) {
            const auto& choice = choices->as_array().front().as_object();
            const auto* delta = choice.if_contains("delta");
            if (delta && delta->is_object()) {
                // llama-server names the reasoning delta reasoning_content under
                // its reasoning format; some builds name it reasoning.
                auto reasoning = text_of(delta->as_object(), "reasoning_content");
                if (reasoning.empty())
                    reasoning = text_of(delta->as_object(), "reasoning");
                const auto content = text_of(delta->as_object(), "content");
                if (!reasoning.empty()) {
                    thought += reasoning;
                    out += event("thought",
                                 boost::json::serialize(boost::json::object{{"text", reasoning}}));
                } else if (!content.empty()) {
                    if (answer.empty())
                        tally.first_token_ms = static_cast<std::uint32_t>(
                            std::chrono::duration_cast<std::chrono::milliseconds>(
                                std::chrono::steady_clock::now() - given.asked)
                                .count());
                    answer += content;
                    out += event("token",
                                 boost::json::serialize(boost::json::object{{"text", content}}));
                }
            }
            if (const auto reason = text_of(choice, "finish_reason"); !reason.empty())
                tally.finish_reason = reason;
        }
        if (const auto* timings = root.if_contains("timings"); timings && timings->is_object()) {
            tally.prompt_tokens = count_of(timings->as_object(), "prompt_n");
            tally.generated_tokens = count_of(timings->as_object(), "predicted_n");
            if (const auto* rate = timings->as_object().if_contains("predicted_per_second");
                rate && rate->is_number())
                tally.tokens_per_second = rate->to_number<double>();
        }
        // The usage chunk carries the whole prompt's length; timings.prompt_n
        // counts only the tokens this request evaluated after a cache reuse.
        if (const auto* usage = root.if_contains("usage"); usage && usage->is_object()) {
            if (const auto tokens = count_of(usage->as_object(), "prompt_tokens"); tokens > 0)
                tally.prompt_tokens = tokens;
            if (const auto tokens = count_of(usage->as_object(), "completion_tokens"); tokens > 0)
                tally.generated_tokens = tokens;
        }
    }
    text.erase(0, start);
    if (!ended)
        kept.snapshot(answer, thought);
    if (!ended && text.size() > line_limit)
        fail(health::failing,
             "llama-server at " + address(server) + " sent a line longer than ORE reads.");
}

void answer_stream::exchange::finish() {
    const auto named = cite(answer, given.passages);
    const auto total_ms =
        static_cast<std::uint32_t>(std::chrono::duration_cast<std::chrono::milliseconds>(
                                       std::chrono::steady_clock::now() - given.asked)
                                       .count());
    auto done = boost::json::serialize(
        boost::json::object{{"cited", boost::json::value_from(named.cited)},
                            {"dropped", boost::json::value_from(named.dropped)},
                            {"answered", !answer.empty()},
                            {"truncated", tally.finish_reason == "length"},
                            {"finishReason", tally.finish_reason},
                            {"firstTokenMs", tally.first_token_ms},
                            {"totalMs", total_ms},
                            {"promptTokens", tally.prompt_tokens},
                            {"generatedTokens", tally.generated_tokens},
                            {"tokensPerSecond", tally.tokens_per_second},
                            {"contextTokens", server.context_tokens},
                            {"historyBudget", given.usage.budget},
                            {"historyTurns", given.usage.turns},
                            {"historyBytes", given.usage.bytes},
                            {"droppedTurns", given.usage.dropped}});
    out += event("done", done);
    settle(turn_end::done, std::move(done));
    ended = true;
}

void answer_stream::exchange::fail(health code, std::string message) {
    auto failure = boost::json::serialize(boost::json::object{
        {"code", to_string(code)},
        {"message", given.names_server ? std::move(message) : failure_without_server(code)}});
    out += event("failure", failure);
    settle(turn_end::failed, std::move(failure));
    ended = true;
}

}
