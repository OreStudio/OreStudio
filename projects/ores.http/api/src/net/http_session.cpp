/* -*- mode: c++; tab-width: 4; indent-tabs-mode: nil; c-basic-offset: 4 -*-
 *
 * Copyright (C) 2025 Marco Craveiro <marco.craveiro@gmail.com>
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
#include "ores.http.api/net/http_session.hpp"
#include "ores.http.api/net/cors.hpp"
#include "ores.http.api/oauth/metadata.hpp"
#include <boost/asio/use_awaitable.hpp>
#include <boost/beast/http/read.hpp>
#include <boost/beast/http/write.hpp>
#include <boost/none.hpp>
#include <boost/url/parse.hpp>
#include <boost/url/url_view.hpp>
#include <boost/uuid/random_generator.hpp>
#include <boost/uuid/uuid_io.hpp>
#include <algorithm>
#include <stdexcept>
#include <string_view>
#include <vector>

namespace ores::http::net {

using namespace ores::logging;

namespace {

/// Names the protected resource metadata on a 401 from the resource ORE's
/// authorization server protects, so a client learns where a person signs in.
void state_where_to_sign_in(domain::http_response& refused,
                            const domain::route& matched,
                            const domain::http_request& req) {
    if (matched.oauth_resource)
        refused.set_header("WWW-Authenticate", oauth::bearer_challenge_for(req));
}

/**
 * @brief What an API answer says when it states no cache rule of its own.
 *
 * A browser may not hold it, and no intermediary may serve it to anybody else.
 */
constexpr std::string_view no_store_answer = "private, no-store";

/// The request target without its query string, which is what a route matches.
std::string route_path(std::string_view target) {
    const auto query = target.find('?');
    return std::string(query == std::string_view::npos ? target : target.substr(0, query));
}

/// Lowercase, because a header's case is not its meaning.
std::string lowercase(std::string text) {
    std::transform(text.begin(), text.end(), text.begin(), [](unsigned char c) {
        return static_cast<char>(std::tolower(c));
    });
    return text;
}

/**
 * The id this session quotes for one request, in the header the web client reads.
 *
 * A person whose screen refused a call quotes the id from the answer, and the same id
 * is on this session's lines for the request, so a failure on screen leads to its log.
 * It is stated the way the BFF states it, so a screen reads it alike on either server.
 */
std::string next_request_id() {
    const auto one = boost::uuids::to_string(boost::uuids::random_generator{}());
    return one.substr(0, one.find('-'));
}

/// Give the request the token its session keeps: a route forwards the caller's
/// token, and a browser holds only an identifier.
void carry_session_token(domain::http_request& req, const std::string& token) {
    if (!token.empty())
        req.headers["authorization"] = "Bearer " + token;
}

/**
 * Every X-Forwarded-For line, in order, as one list. A proxy may append a line of
 * its own rather than extend the first, and the first line is the client's to
 * write, so reading it alone would let a client choose whom it counts as.
 */
std::string forwarded_for_of(const boost::beast::http::fields& fields) {
    std::string out;
    for (auto [it, end] = fields.equal_range("X-Forwarded-For"); it != end; ++it) {
        if (!out.empty())
            out += ',';
        out.append(it->value());
    }
    return out;
}

/// Methods that change something, and so need proof of intent.
bool changes_something(domain::http_method method) {
    switch (method) {
        case domain::http_method::post:
        case domain::http_method::put:
        case domain::http_method::patch:
        case domain::http_method::delete_:
            return true;
        case domain::http_method::get:
        case domain::http_method::head:
        case domain::http_method::options:
            return false;
    }
    return true;
}

}

namespace beast = boost::beast;
namespace http = beast::http;
namespace asio = boost::asio;

/*
 * The types below are named, and outside the anonymous namespace, because a
 * coroutine's frame holds its locals: a lambda or a local type there gives the
 * frame a subobject with no linkage. gcc refuses that under -Wsubobject-linkage
 * once a unity build makes this file a header of the unity source, and the
 * project builds with -Werror on every toolchain.
 */

/// Aborts the sink unless it was published. abort() does nothing once published.
struct discard_unless_published final {
    domain::body_sink* sink;
    ~discard_unless_published() {
        if (sink != nullptr)
            sink->abort();
    }
};

/// Gives up a renewal claim on every path out, cancellation included.
struct renewal_claim final {
    domain::session_store& store;
    const std::string& identifier;
    bool failed = true;
    ~renewal_claim() {
        store.end_renewal(identifier, failed);
    }
};

/// A session's renewal, as the worker pool runs it: it blocks on IAM.
struct run_token_renewal final {
    const domain::token_renewer& renew;
    const std::string& token;

    asio::awaitable<domain::token_renewal> operator()() const {
        co_return renew(token);
    }
};

/// A bearer exchange, as the worker pool runs it: it may block on IAM.
struct run_bearer_exchange final {
    const domain::bearer_exchanger& exchange;
    const std::string& bearer;
    const std::string& client_address;

    asio::awaitable<std::optional<domain::bearer_exchange>> operator()() const {
        co_return exchange(bearer, client_address);
    }
};

/// A call's record, as the worker pool runs it: it may write to a store.
struct run_call_record final {
    const domain::exchanged_call_recorder& record;
    const domain::exchanged_call& call;

    asio::awaitable<bool> operator()() const {
        record(call);
        co_return true;
    }
};

/// A write's hold, as the worker pool runs it: it calls other services.
struct run_write_hold final {
    const domain::exchanged_write_holder& hold;
    const domain::http_request& req;
    const std::string& route;

    asio::awaitable<std::optional<domain::http_response>> operator()() const {
        co_return hold(req, route);
    }
};

/// The route handler, as the worker pool runs it.
struct run_route_handler final {
    const domain::request_handler& handler;
    const domain::http_request& request;

    asio::awaitable<domain::http_response> operator()() const {
        return handler(request);
    }
};

/**
 * @brief The next piece of a streamed body, from whichever source it has.
 *
 * A synchronous source always has its next piece, so the coroutine that wraps it
 * never suspends; one that waits suspends the response and leaves the thread to
 * other work, which is the whole point of the awaitable form.
 */
asio::awaitable<std::size_t> read_response_piece(const domain::http_response& resp,
                                                 std::span<char> into) {
    if (resp.body_stream != nullptr)
        co_return resp.body_stream->read(into);
    co_return co_await resp.body_awaitable->read(into);
}

http_session::http_session(asio::ip::tcp::socket socket,
                           std::shared_ptr<router> router,
                           std::shared_ptr<ores::security::jwt::jwt_authenticator> verifier,
                           std::shared_ptr<worker_pool> workers,
                           const http_server_options& options,
                           session_bytes_callback bytes_callback,
                           server_counters* counters,
                           std::shared_ptr<domain::session_store> sessions,
                           domain::cookie_settings cookie,
                           std::shared_ptr<rate_limiting> limits,
                           domain::credential_exchange credentials)
    : stream_(std::move(socket))
    , router_(std::move(router))
    , verifier_(std::move(verifier))
    , workers_(std::move(workers))
    , options_(options)
    , cors_(make_cors_policy(options_))
    , bytes_callback_(std::move(bytes_callback))
    , counters_(counters)
    , sessions_(std::move(sessions))
    , cookie_(std::move(cookie))
    , limits_(std::move(limits))
    , credentials_(std::move(credentials)) {

    auto endpoint = stream_.socket().remote_endpoint();
    peer_ = endpoint.address();
    remote_address_ = peer_.to_string();
    ORES_LOG_SEV(lg(), debug) << "HTTP session created for: " << remote_address_ << ":"
                              << endpoint.port();
}

asio::awaitable<void> http_session::run() {
    ORES_LOG_SEV(lg(), info) << "Starting HTTP session for: " << remote_address_;

    beast::error_code ec;
    stream_.expires_after(options_.request_timeout);

    try {
        for (;;) {
            /*
             * The stream applies this timeout to every operation that follows,
             * so it bounds each header read, each body chunk and each write on
             * this connection. A handler that ran for longer than the timeout
             * does not leave the next request with an expired clock.
             */
            stream_.expires_after(options_.request_timeout);
            /*
             * The headers are read first, on their own, so the limit and the sink
             * can be decided by the route the request addresses before any of the
             * body is read. Reading the message whole would force one limit on
             * every route: small enough for a JSON call is too small for an
             * engine package, and large enough for a package is a body bomb
             * everywhere else. So the parser carries no body limit while the
             * headers are read: Beast compares the declared length against that
             * limit as the headers finish, and a limit here would end the session
             * over a body it has not read. The route's limit is set below, once
             * the route is known, and it is the one that governs the body.
             */
            http::request_parser<http::buffer_body> parser;
            parser.header_limit(options_.max_header_size);
            parser.body_limit(boost::none);
            co_await http::async_read_header(stream_, buffer_, parser, asio::use_awaitable);

            const auto version = parser.get().version();
            const auto keep_alive = parser.get().keep_alive();
            const auto subject = std::string(parser.get().target());

            /*
             * Worked out before the first refusal this request may earn, and from the
             * target the BFF read: an API answer may hold a person's rows or a refusal
             * that names why, and neither may come back out of a cache later.
             *
             * The test is the BFF's own, so the two servers agree on which paths are
             * API paths: an absolute-form target, which a proxy sends and this server
             * is never behind, does not match, and neither does a bare "/api", which
             * no route answers.
             */
            uncacheable_answer_ = subject.starts_with("/api/");

            ORES_LOG_SEV(lg(), debug) << "Received request: " << parser.get().method_string() << " "
                                      << subject << " from " << remote_address_;

            /*
             * The route is resolved before the body, because the limit and the
             * sink both come from it, and matching once keeps the pattern off the
             * path the body takes.
             */
            std::unordered_map<std::string, std::string> path_params;
            auto route = router_->match(
                convert_method(parser.get().method()), route_path(subject), path_params);
            const auto limit = body_limit_for(route);

            /*
             * A policy that counts the client runs before the body is read, so a
             * refused request costs a header parse. One that counts the account
             * runs once the credential is proved.
             */
            std::optional<rate_note> note;
            if (limits_ != nullptr) {
                client_ = client_of(peer_, forwarded_for_of(parser.get()), limits_->trusted);
                const auto& policy = limits_->policies.for_route(route);
                if (policy.key == rate_key::client) {
                    const auto decision = limits_->limiter.take(policy, client_);
                    if (!decision.allowed) {
                        co_await refuse_rate_limited(
                            version, subject, policy, decision, client_, false);
                        break;
                    }
                    note = rate_note{&policy, decision};
                }
            }

            const auto declared = parser.content_length().value_or(0);
            if (declared > limit) {
                co_await refuse_too_large(version, subject, declared);
                break;
            }

            // A client that asks before sending is told to send, and only once
            // the body is known to be acceptable.
            if (beast::iequals(parser.get()[http::field::expect], "100-continue")) {
                static constexpr std::string_view cont = "HTTP/1.1 100 Continue\r\n\r\n";
                co_await asio::async_write(stream_, asio::buffer(cont), asio::use_awaitable);
            }

            parser.body_limit(limit);

            auto domain_req = convert_request(parser.get().base());
            domain_req.path_params = std::move(path_params);

            /*
             * The sink belongs to this request, so a session that keeps its
             * connection holds nothing once the request is answered. A factory
             * that refuses the request says so with invalid_argument, which is a
             * bad request and not a fault; the body is not read, so nothing has
             * been written.
             */
            std::unique_ptr<domain::body_sink> sink;
            std::string refused_request;
            std::string sink_failed;
            if (route && route->sink) {
                try {
                    sink = route->sink(domain_req);
                } catch (const std::invalid_argument& e) {
                    refused_request = e.what();
                } catch (const std::exception& e) {
                    sink_failed = e.what();
                }
                if (sink == nullptr && refused_request.empty() && sink_failed.empty())
                    sink_failed = "the route produced no sink";
            }

            if (!refused_request.empty()) {
                co_await refuse(version,
                                subject,
                                domain::http_status::bad_request,
                                refused_request,
                                "the route will not take this request");
                break;
            }

            if (!sink_failed.empty()) {
                co_await refuse_destination(version, subject, sink_failed);
                break;
            }

            domain_req.sink = sink.get();

            /*
             * Every path that does not publish leaves the bytes discarded, and the
             * guard is what makes that true of the refused, the failed and the
             * abandoned request alike.
             */
            discard_unless_published discard_guard{sink.get()};

            std::string content;
            std::uint64_t byte_count = 0;
            const auto outcome = co_await read_body(parser, sink.get(), content, byte_count);
            if (outcome != body_outcome::complete) {
                if (outcome == body_outcome::too_large)
                    co_await refuse_too_large(version, subject, limit);
                else
                    co_await refuse_destination(
                        version, subject, "the body could not be written where it goes");
                break;
            }

            // The body has been consumed, so the message is released for its
            // framing and not for its bytes.
            parser.release();

            domain_req.body = std::move(content);
            domain_req.body_bytes = byte_count;
            if (counters_ != nullptr) {
                counters_->requests.fetch_add(1, std::memory_order_relaxed);
                counters_->request_bytes.fetch_add(byte_count, std::memory_order_relaxed);
            }
            co_await handle_request(
                std::move(domain_req), std::move(route), keep_alive, std::move(note));
            if (sink != nullptr && !sink->published())
                ORES_LOG_SEV(lg(), warn)
                    << "The handler for " << subject << " answered without publishing its body";

            if (!keep_alive) {
                ORES_LOG_SEV(lg(), debug) << "Client requested connection close";
                break;
            }
        }
    } catch (const boost::system::system_error& e) {
        /*
         * A client that closes a kept-alive connection leaves the read of its next
         * request with no bytes to read, which the parser reports as end of stream.
         * That is a session ending and not a failure: the requests it made were
         * answered, and the connection outlived them by design. Logged as a
         * warning it reads as a fault that never happened, once per connection a
         * browser opens and closes.
         */
        if (e.code() != beast::errc::not_connected && e.code() != asio::error::eof &&
            e.code() != asio::error::operation_aborted && e.code() != http::error::end_of_stream) {
            ORES_LOG_SEV(lg(), warn) << "Session error for " << remote_address_ << ": " << e.what();
        } else {
            ORES_LOG_SEV(lg(), debug)
                << "Session ended for " << remote_address_ << ": " << e.what();
        }
    }

    ORES_LOG_SEV(lg(), info) << "HTTP session ended for: " << remote_address_;

    // Graceful shutdown
    stream_.socket().shutdown(asio::ip::tcp::socket::shutdown_send, ec);
}

asio::awaitable<void> http_session::refuse(unsigned version,
                                           std::string_view subject,
                                           domain::http_status status,
                                           std::string_view reason,
                                           std::string_view note) {
    ORES_LOG_SEV(lg(), warn) << "Refusing " << subject << ": " << note;
    // The request that would earn them was never read, so no origin is stated.
    cors_headers_.clear();
    request_id_.clear();
    /*
     * No target was read, so the prefix cannot say whether this was an API path. A
     * refusal is never worth keeping either way, and a cache may hold a 4xx it is
     * given no freshness rule for.
     */
    uncacheable_answer_ = true;
    auto response = domain::http_response::error(status, std::string(reason));
    co_await write_response(response, version, false, true);
}

void http_session::apply_cache_rule(http::fields& head) const {
    if (uncacheable_answer_ && head.count(http::field::cache_control) == 0)
        head.set(http::field::cache_control, no_store_answer);
}

asio::awaitable<void> http_session::refuse_rate_limited(unsigned version,
                                                        std::string_view subject,
                                                        const rate_policy& policy,
                                                        const rate_decision& decision,
                                                        std::string_view caller,
                                                        bool keep_alive) {
    if (counters_ != nullptr)
        counters_->record_rate_limited(policy.name);
    if (limits_->may_warn())
        ORES_LOG_SEV(lg(), warn) << "Refusing " << subject << " for " << caller
                                 << " under the rate policy " << policy.name
                                 << "; further refusals are logged at debug for ten seconds";
    else
        ORES_LOG_SEV(lg(), debug) << "Refusing " << subject << " for " << caller
                                  << " under the rate policy " << policy.name;
    co_await write_response(rate_limited(policy, decision), version, keep_alive, true);
}

asio::awaitable<bool> http_session::renew_if_due(const std::string& identifier,
                                                 domain::session_record& record) {
    if (!credentials_.renew)
        co_return true;
    /*
     * A token is renewed once three quarters of its life have passed, so the
     * request that renews it, and every request that arrives while it does, still
     * holds a token that is valid.
     */
    const auto now = std::chrono::system_clock::now();
    const auto lifetime = record.claims.expires_at - record.claims.issued_at;
    const auto remaining = record.claims.expires_at - now;
    // A token whose life is not positive states nothing to renew by.
    if (lifetime <= decltype(lifetime)::zero() || remaining > lifetime / 4 ||
        !sessions_->begin_renewal(identifier))
        co_return true;

    renewal_claim claim{*sessions_, identifier};
    const auto token = record.token;
    domain::token_renewal renewal;
    try {
        renewal = workers_ != nullptr ?
                      co_await workers_->run(run_token_renewal{credentials_.renew, token}) :
                      credentials_.renew(token);
    } catch (const std::exception& e) {
        ORES_LOG_SEV(lg(), warn) << "A session's token was not renewed: " << e.what();
    }

    using outcome = domain::token_renewal::outcome;
    if (renewal.result == outcome::refused) {
        ORES_LOG_SEV(lg(), info) << "IAM refused to renew a session's token; the session ends";
        claim.failed = false;
        sessions_->close(identifier);
        co_return false;
    }
    if (renewal.result == outcome::renewed && renewal.claims) {
        claim.failed = false;
        sessions_->update(identifier, [&](domain::session_record& r) {
            r.token = renewal.token;
            r.claims = *renewal.claims;
        });
        record.token = renewal.token;
        record.claims = *renewal.claims;
    }
    co_return true;
}

asio::awaitable<bool> http_session::refused_failed_credential(unsigned version,
                                                              std::string_view subject,
                                                              bool keep_alive) {
    if (limits_ == nullptr)
        co_return false;
    const auto& policy = limits_->policies.for_route(std::nullopt);
    const auto decision = limits_->limiter.take(policy, client_);
    if (decision.allowed)
        co_return false;
    co_await refuse_rate_limited(version, subject, policy, decision, client_, keep_alive);
    co_return true;
}

asio::awaitable<void>
http_session::refuse_too_large(unsigned version, std::string_view subject, std::uint64_t size) {
    if (counters_ != nullptr)
        counters_->refused_too_large.fetch_add(1, std::memory_order_relaxed);
    co_await refuse(version,
                    subject,
                    domain::http_status::payload_too_large,
                    "The request body is larger than this route accepts.",
                    "a body of " + std::to_string(size) + " bytes is past the limit");
}

asio::awaitable<void> http_session::refuse_destination(unsigned version,
                                                       std::string_view subject,
                                                       std::string_view note) {
    co_await refuse(version,
                    subject,
                    domain::http_status::internal_server_error,
                    "The request body could not be stored.",
                    note);
}

asio::awaitable<http_session::body_outcome>
http_session::read_body(http::request_parser<http::buffer_body>& parser,
                        domain::body_sink* sink,
                        std::string& content,
                        std::uint64_t& byte_count) {
    /*
     * One chunk at a time, so the body costs the chunk and not itself. The buffer
     * belongs to this call, so a session that is idle between requests holds no
     * body memory at all.
     */
    auto chunk = std::vector<char>(options_.body_chunk_size);

    while (!parser.is_done()) {
        auto& view = parser.get().body();
        view.data = chunk.data();
        view.size = chunk.size();

        /*
         * No deadline is set here: the stream arms its own timeout for every
         * operation, so each read gets the full request timeout. That bounds the
         * gap between chunks and not the length of the transfer, which is what a
         * large body needs, and a client that stops sending is closed rather than
         * held.
         */
        try {
            co_await http::async_read_some(stream_, buffer_, parser, asio::use_awaitable);
        } catch (const boost::system::system_error& e) {
            if (e.code() == http::error::need_buffer) {
                // The chunk filled, which is the loop going round again.
            } else if (e.code() == http::error::body_limit) {
                co_return body_outcome::too_large;
            } else {
                throw;
            }
        }

        const auto taken = chunk.size() - view.size;
        byte_count += taken;
        if (taken == 0)
            continue;

        if (sink != nullptr) {
            if (!sink->consume(std::string_view(chunk.data(), taken)))
                co_return body_outcome::destination_failed;
        } else {
            content.append(chunk.data(), taken);
        }
    }

    if (sink != nullptr && !sink->finish())
        co_return body_outcome::destination_failed;

    co_return body_outcome::complete;
}

std::uint64_t http_session::body_limit_for(const std::optional<domain::route>& route) const {
    const auto ceiling = options_.max_body_size;
    const auto fallback = std::min<std::uint64_t>(options_.default_max_body_size, ceiling);
    if (!route)
        return fallback;

    const auto stated =
        route->max_body_size == 0 ? options_.default_max_body_size : route->max_body_size;
    return std::min<std::uint64_t>(stated, ceiling);
}

asio::awaitable<void> http_session::handle_request(domain::http_request domain_req,
                                                   std::optional<domain::route> route,
                                                   bool keep_alive,
                                                   std::optional<rate_note> note) {

    const auto started = std::chrono::steady_clock::now();
    auto bearer_was_exchanged = false;
    const auto path = route_path(domain_req.target);
    const auto version =
        static_cast<unsigned>(domain_req.http_version_major * 10 + domain_req.http_version_minor);

    // Worked out once, so every answer this request produces carries them.
    cors_headers_ = cors_headers(cors_, domain_req.get_header("Origin"));
    request_id_ = next_request_id();

    ORES_LOG_SEV(lg(), trace) << "Processing request path: " << path
                              << " method: " << static_cast<int>(domain_req.method)
                              << " request: " << request_id_;

    // Handle CORS preflight
    if (options_.enable_cors && domain_req.method == domain::http_method::options) {
        domain::http_response cors_resp;
        cors_resp.status = domain::http_status::no_content;
        for (const auto& [name, value] :
             cors_preflight_headers(cors_, domain_req.get_header("Origin")))
            cors_resp.set_header(name, value);

        co_await write_response(cors_resp, version, keep_alive, true);
        co_return;
    }

    // The route was resolved before the body was read.
    auto matched = std::move(route);

    if (!matched) {
        ORES_LOG_SEV(lg(), debug) << "No route matched for: " << static_cast<int>(domain_req.method)
                                  << " " << path;
        auto not_found = domain::http_response::not_found("Endpoint not found");
        if (note)
            state_rate_limit(not_found, *note->policy, note->decision);
        co_await write_response(not_found, version, keep_alive, true);
        co_return;
    }

    ORES_LOG_SEV(lg(), debug) << "Route matched: " << matched->pattern;

    /*
     * One identity, two proofs. A machine client presents a bearer token. A browser
     * presents the cookie a sign-in gave it, and the store says what that session may
     * do: its claims were taken when it signed in, so the store is the authority for
     * it and the token inside is not verified again. The session path is a different
     * proof and not a cache of the first.
     */
    if (matched->requires_auth) {
        std::optional<ores::security::jwt::jwt_claims> claims;
        auto clear_the_cookie = false;
        auto session_proof = false;

        if (const auto token = domain_req.get_bearer_token(); token.has_value()) {
            /*
             * A route that requires authentication fails closed. If the server
             * cannot verify anybody -- no verifier configured, or the public key
             * failed to load -- it must not serve anybody. There is deliberately no
             * second verifier to fall back to: one way of being believed.
             */
            auto* effective = verifier_.get();
            if (effective == nullptr || !effective->is_configured()) {
                ORES_LOG_SEV(lg(), error)
                    << "Route requires authentication but no JWT verifier is "
                    << "configured; refusing " << matched->pattern << " from " << remote_address_;
                auto unauthorized = domain::http_response::unauthorized(
                    "Authentication is not configured on this server");
                co_await write_response(unauthorized, version, keep_alive, true);
                co_return;
            }

            /*
             * A bearer value that is not a token, such as an LLM agent's key, is
             * exchanged first, and the token IAM issues for it is verified and
             * relayed like any other. A refusal is a failed credential. The value
             * is never logged.
             */
            auto bearer = *token;
            if (credentials_.exchange) {
                std::optional<domain::bearer_exchange> exchanged;
                try {
                    exchanged = workers_ != nullptr ?
                                    co_await workers_->run(run_bearer_exchange{
                                        credentials_.exchange, bearer, remote_address_}) :
                                    credentials_.exchange(bearer, remote_address_);
                } catch (const std::exception& e) {
                    ORES_LOG_SEV(lg(), warn) << "A bearer exchange failed for " << matched->pattern
                                             << " from " << remote_address_ << ": " << e.what();
                    exchanged = domain::bearer_exchange{
                        .result = domain::bearer_exchange::outcome::unavailable};
                }
                if (exchanged) {
                    if (exchanged->result == domain::bearer_exchange::outcome::unavailable) {
                        ORES_LOG_SEV(lg(), warn) << "A bearer exchange could not be made for "
                                                 << matched->pattern << " from " << remote_address_;
                        auto unavailable = domain::http_response::error(
                            domain::http_status::service_unavailable,
                            "The credential could not be checked now; retry shortly.");
                        unavailable.set_header("Retry-After", "5");
                        co_await write_response(unavailable, version, keep_alive, true);
                        co_return;
                    }
                    if (exchanged->result == domain::bearer_exchange::outcome::refused) {
                        ORES_LOG_SEV(lg(), warn) << "Refused a bearer exchange for "
                                                 << matched->pattern << " from " << remote_address_;
                        if (co_await refused_failed_credential(
                                version, matched->pattern, keep_alive))
                            co_return;
                        auto unauthorized =
                            domain::http_response::api_error(domain::http_status::unauthorized,
                                                             "invalid-credentials",
                                                             "The credential was not accepted.");
                        state_where_to_sign_in(unauthorized, *matched, domain_req);
                        co_await write_response(unauthorized, version, keep_alive, true);
                        co_return;
                    }
                    bearer = exchanged->token;
                    bearer_was_exchanged = true;
                    carry_session_token(domain_req, bearer);
                }
            }

            auto claims_result = effective->validate(bearer);
            if (!claims_result) {
                ORES_LOG_SEV(lg(), warn)
                    << "Invalid token for " << matched->pattern << " from " << remote_address_
                    << ": " << ores::security::jwt::to_string(claims_result.error());
                if (co_await refused_failed_credential(version, matched->pattern, keep_alive))
                    co_return;
                auto unauthorized = domain::http_response::api_error(
                    domain::http_status::unauthorized,
                    "invalid-credentials",
                    ores::security::jwt::to_string(claims_result.error()));
                state_where_to_sign_in(unauthorized, *matched, domain_req);
                co_await write_response(unauthorized, version, keep_alive, true);
                co_return;
            }
            claims = std::move(claims_result.value());
        } else if (sessions_ != nullptr) {
            const auto identifier =
                domain::session_cookie::read(domain_req.get_header("cookie"), cookie_);
            if (identifier.has_value()) {
                auto record = sessions_->touch(*identifier);
                if (record.has_value() && co_await renew_if_due(*identifier, *record)) {
                    claims = std::move(record->claims);
                    session_proof = true;
                    carry_session_token(domain_req, record->token);
                } else {
                    /*
                     * The browser holds a session this server no longer has, so the
                     * cookie is worthless and telling the browser to drop it is what
                     * turns a refusal into a sign-in page rather than a loop.
                     */
                    clear_the_cookie = true;
                }
            }
        }

        if (!claims.has_value()) {
            ORES_LOG_SEV(lg(), warn)
                << "No usable credential for " << matched->pattern << " from " << remote_address_;
            if (co_await refused_failed_credential(version, matched->pattern, keep_alive))
                co_return;
            /*
             * A cookie this server no longer holds is a session that ended, and
             * the browser signs in again on that word rather than showing it as a
             * refusal of what the person did.
             */
            auto unauthorized =
                clear_the_cookie ?
                    domain::http_response::api_error(domain::http_status::unauthorized,
                                                     "session-expired",
                                                     "The session has ended; sign in again.") :
                    domain::http_response::unauthorized(
                        "A bearer token or a session cookie is required");
            if (clear_the_cookie)
                unauthorized.set_header("Set-Cookie", domain::session_cookie::clear(cookie_));
            state_where_to_sign_in(unauthorized, *matched, domain_req);
            co_await write_response(unauthorized, version, keep_alive, true);
            co_return;
        }

        domain_req.authenticated_user = std::move(*claims);
        ORES_LOG_SEV(lg(), debug) << "Authenticated user: "
                                  << domain_req.authenticated_user->subject;

        /*
         * A bearer token is proof enough of intent: a browser did not attach it by
         * accident, and a cross-site form cannot set the header that carries it. A
         * cookie is different, and only a session request is guarded here.
         */
        if (session_proof && changes_something(domain_req.method)) {
            if (const auto refusal = csrf_refusal(domain_req); refusal.has_value()) {
                ORES_LOG_SEV(lg(), warn) << "Refusing " << matched->pattern << " from "
                                         << remote_address_ << ": " << *refusal;
                auto forbidden = domain::http_response::forbidden(*refusal);
                co_await write_response(forbidden, version, keep_alive, true);
                co_return;
            }
        }

        if (!matched->required_roles.empty()) {
            auto has_required_role = false;
            for (const auto& required : matched->required_roles) {
                for (const auto& user_role : domain_req.authenticated_user->roles) {
                    if (user_role == required) {
                        has_required_role = true;
                        break;
                    }
                }
                if (has_required_role)
                    break;
            }

            if (!has_required_role) {
                ORES_LOG_SEV(lg(), warn) << "User " << domain_req.authenticated_user->subject
                                         << " lacks required role for " << matched->pattern;
                auto forbidden = domain::http_response::forbidden("Insufficient permissions");
                co_await write_response(forbidden, version, keep_alive, true);
                co_return;
            }
        }

        if (limits_ != nullptr) {
            const auto& policy = limits_->policies.for_route(matched);
            if (policy.key == rate_key::account) {
                const auto& account = domain_req.authenticated_user->subject;
                const auto decision = limits_->limiter.take(policy, account);
                if (!decision.allowed) {
                    co_await refuse_rate_limited(
                        version, matched->pattern, policy, decision, account, keep_alive);
                    co_return;
                }
                note = rate_note{&policy, decision};
            }
        }
    } else if (sessions_ != nullptr && !changes_something(domain_req.method) &&
               !domain_req.get_bearer_token().has_value()) {
        /*
         * An open read answers a visitor and a signed-in browser alike, but some
         * say more to the second, so a live session is read and never required.
         * Only a read: an open write has no proof of intent, so it must not act
         * as the browser's session.
         */
        if (const auto identifier =
                domain::session_cookie::read(domain_req.get_header("cookie"), cookie_);
            identifier.has_value()) {
            auto record = sessions_->touch(*identifier);
            if (record.has_value() && co_await renew_if_due(*identifier, *record)) {
                domain_req.authenticated_user = std::move(record->claims);
                carry_session_token(domain_req, record->token);
            }
        }
    }

    /*
     * The handler blocks on the service that owns the data, so it runs on the
     * worker pool and not here. This thread stays free to serve every other
     * connection while one request waits on a slow service. A null pool keeps
     * the old behaviour, which only a test wants.
     */
    domain::http_response response;
    if (workers_ != nullptr && workers_->saturated()) {
        ORES_LOG_SEV(lg(), warn) << "Refusing " << matched->pattern << ": the handler pool holds "
                                 << workers_->inflight() << " requests already";
        response = domain::http_response::error(domain::http_status::service_unavailable,
                                                "The server is saturated. Try again shortly.");
    } else {
        try {
            /*
             * A write made with an exchanged value, such as an LLM agent's key,
             * is held for its person instead of running, unless it is exempt.
             */
            std::optional<domain::http_response> held;
            if (bearer_was_exchanged && credentials_.hold && matched->catalogue.writes)
                held = workers_ != nullptr ? co_await workers_->run(run_write_hold{
                                                 credentials_.hold, domain_req, matched->pattern}) :
                                             credentials_.hold(domain_req, matched->pattern);
            ORES_LOG_SEV(lg(), trace) << "Executing handler for: " << matched->pattern;
            if (held) {
                response = std::move(*held);
            } else if (workers_ != nullptr) {
                const auto handler = matched->handler;
                response = co_await workers_->run(run_route_handler{handler, domain_req});
            } else {
                response = co_await matched->handler(domain_req);
            }
            ORES_LOG_SEV(lg(), debug)
                << "Handler completed with status: " << static_cast<int>(response.status);
        } catch (const std::exception& e) {
            ORES_LOG_SEV(lg(), error)
                << "Handler exception for " << matched->pattern << ": " << e.what();
            response = domain::http_response::internal_error(e.what());
        }
    }

    // Add server header
    response.set_header("Server", options_.server_identifier);

    if (note)
        state_rate_limit(response, *note->policy, note->decision);

    co_await write_response(
        response, version, keep_alive, domain_req.method != domain::http_method::head);

    // A call made with an exchanged value, such as an LLM agent's key, is
    // recorded once it is answered, reads as well as writes.
    if (bearer_was_exchanged && credentials_.record && domain_req.authenticated_user) {
        const domain::exchanged_call call{
            .claims = *domain_req.authenticated_user,
            .method = std::string(domain::method_name(domain_req.method)),
            .route = matched->pattern,
            .status = static_cast<int>(response.status),
            .duration = std::chrono::duration_cast<std::chrono::milliseconds>(
                std::chrono::steady_clock::now() - started)};
        try {
            if (workers_ != nullptr)
                co_await workers_->run(run_call_record{credentials_.record, call});
            else
                credentials_.record(call);
        } catch (const std::exception& e) {
            ORES_LOG_SEV(lg(), error) << "A call made with an exchanged credential was not "
                                      << "recorded for " << matched->pattern << ": " << e.what();
        }
    }

    // Update session bytes if we have an authenticated user with session info
    if (bytes_callback_ && domain_req.authenticated_user &&
        domain_req.authenticated_user->session_id &&
        domain_req.authenticated_user->session_start_time) {
        try {
            bytes_callback_(*domain_req.authenticated_user->session_id,
                            *domain_req.authenticated_user->session_start_time,
                            response.body.size(),
                            domain_req.sink != nullptr ? domain_req.body_bytes :
                                                         domain_req.body.size());
        } catch (const std::exception& e) {
            ORES_LOG_SEV(lg(), warn) << "Failed to update session bytes: " << e.what();
        }
    }
}

domain::http_request http_session::convert_request(const http::header<true>& head) {

    domain::http_request result;
    result.method = convert_method(head.method());
    result.target = std::string(head.target());
    result.remote_address = remote_address_;

    // Extract HTTP version (e.g., 11 = HTTP/1.1, 20 = HTTP/2)
    auto version = head.version();
    result.http_version_major = static_cast<std::uint16_t>(version / 10);
    result.http_version_minor = static_cast<std::uint16_t>(version % 10);

    // Copy headers (normalize keys to lowercase for case-insensitive lookup per RFC 7230)
    for (const auto& field : head) {
        std::string key = std::string(field.name_string());
        std::transform(
            key.begin(), key.end(), key.begin(), [](unsigned char c) { return std::tolower(c); });
        result.headers[key] = std::string(field.value());
    }

    // Parse query parameters
    parse_query_params(result.target, result);

    return result;
}

http::response<http::string_body> http_session::convert_response(const domain::http_response& resp,
                                                                 unsigned version,
                                                                 bool keep_alive) {

    http::response<http::string_body> result;
    result.version(version);
    result.result(static_cast<http::status>(static_cast<unsigned>(resp.status)));
    result.body() = resp.body;
    result.set(http::field::content_type, resp.content_type);
    result.keep_alive(keep_alive);
    result.prepare_payload();

    // Copy custom headers
    for (const auto& [name, value] : resp.headers) {
        result.set(name, value);
    }

    // What a browser needs to read this answer, added whatever the status is.
    for (const auto& [name, value] : cors_headers_) {
        result.set(name, value);
    }
    if (!request_id_.empty()) {
        result.set("x-request-id", request_id_);
    }
    apply_cache_rule(result.base());

    return result;
}

std::optional<std::string> http_session::csrf_refusal(const domain::http_request& req) const {
    /*
     * A form can post cross-site with a cookie attached, so the cookie is not evidence
     * of intent. Two things a form cannot do are required instead: name an origin it
     * does not have, and set a header that is not on the form's allowed list.
     */
    if (req.get_header("x-ores-request").empty())
        return "A session request must carry the X-Ores-Request header";

    const auto origin = req.get_header("origin");
    if (origin.empty())
        return "A session request must carry an Origin";

    const auto expected =
        std::string(cookie_.secure ? "https://" : "http://") + lowercase(req.get_header("host"));
    if (lowercase(origin) == expected)
        return std::nullopt;

    /*
     * The same bundle is served by more than one deployment while the port is in
     * progress, and a page on one of them writes to another. Such a page states its own
     * origin, not the host it is calling, so the list of deployments we trust is the
     * other place a write may come from. A wildcard states no such list, and answers
     * only reads, so a wildcard deployment refuses this as it always did.
     */
    if (cors_.names(origin))
        return std::nullopt;

    return "The Origin does not match this deployment";
}

asio::awaitable<void> http_session::write_response(const domain::http_response& resp,
                                                   unsigned version,
                                                   bool keep_alive,
                                                   bool send_body) {
    const auto streamed = resp.body_stream != nullptr || resp.body_awaitable != nullptr;
    if (counters_ != nullptr) {
        counters_->record_response(static_cast<unsigned>(resp.status));
        const auto bytes = resp.body_stream != nullptr ? resp.body_stream->size().value_or(0) :
                           resp.body_awaitable != nullptr ?
                                                         resp.body_awaitable->size().value_or(0) :
                                                         resp.body.size();
        counters_->response_bytes.fetch_add(bytes, std::memory_order_relaxed);
    }

    /*
     * The clock was last set before the request was read, so a handler that ran for
     * longer than the timeout leaves it expired, and a write on an expired clock
     * closes the connection with no answer.
     */
    stream_.expires_after(options_.request_timeout);

    if (!streamed) {
        auto beast_resp = convert_response(resp, version, keep_alive);
        co_await http::async_write(stream_, beast_resp, asio::use_awaitable);
        co_return;
    }

    /*
     * The headers go out first and the body follows from the source, so a file is
     * never held and a stream can be written while it is still being produced. A
     * source that states its length gets Content-Length; one that does not gets
     * chunked framing, which is how the client knows where the body ends.
     */
    http::response<http::buffer_body> head;
    head.version(version);
    head.result(static_cast<http::status>(static_cast<unsigned>(resp.status)));
    head.set(http::field::content_type, resp.content_type);
    head.keep_alive(keep_alive);
    for (const auto& [name, value] : resp.headers)
        head.set(name, value);
    for (const auto& [name, value] : cors_headers_)
        head.set(name, value);
    if (!request_id_.empty())
        head.set("x-request-id", request_id_);
    apply_cache_rule(head.base());

    const auto declared =
        resp.body_stream != nullptr ? resp.body_stream->size() : resp.body_awaitable->size();
    if (declared.has_value())
        head.content_length(*declared);
    else
        head.chunked(true);

    http::response_serializer<http::buffer_body> serializer{head};
    co_await http::async_write_header(stream_, serializer, asio::use_awaitable);

    if (!send_body)
        co_return;

    auto buffer = std::vector<char>(options_.response_chunk_size);

    for (;;) {
        const auto taken =
            co_await read_response_piece(resp, std::span(buffer.data(), buffer.size()));
        // The serializer reads the message it was given, so the body is set there.
        auto& body = head.body();
        body.data = buffer.data();
        body.size = taken;
        body.more = taken != 0;

        /*
         * The clock bounds one write and not the whole body: a body that is
         * produced as it is written, an answer or a stream of changes, may last
         * far longer than a request, and a clock set once before the request
         * would end it mid-body however well the client reads.
         */
        stream_.expires_after(options_.request_timeout);

        /*
         * A source that fails here cannot become a status: the headers are already
         * on the wire. The exception leaves the session, which closes the
         * connection, so the client sees a body shorter than its length rather than
         * waiting for one that will never arrive.
         */
        try {
            co_await http::async_write(stream_, serializer, asio::use_awaitable);
        } catch (const boost::system::system_error& e) {
            /*
             * A buffer body has no more to give when it has given what it holds,
             * which Beast reports as need_buffer and not as a failure.
             */
            if (e.code() != http::error::need_buffer)
                throw;
        }
        if (taken == 0)
            break;
    }
}

domain::http_method http_session::convert_method(http::verb verb) {
    switch (verb) {
        case http::verb::get:
            return domain::http_method::get;
        case http::verb::post:
            return domain::http_method::post;
        case http::verb::put:
            return domain::http_method::put;
        case http::verb::patch:
            return domain::http_method::patch;
        case http::verb::delete_:
            return domain::http_method::delete_;
        case http::verb::head:
            return domain::http_method::head;
        case http::verb::options:
            return domain::http_method::options;
        default:
            return domain::http_method::get;
    }
}

void http_session::parse_query_params(const std::string& target, domain::http_request& req) {

    auto result = boost::urls::parse_uri_reference(target);
    if (!result) {
        ORES_LOG_SEV(lg(), warn) << "Failed to parse URI: " << target;
        return;
    }

    for (const auto& param : result->params()) {
        // A query that names nothing — a bare "?" or a doubled "&" — states no
        // parameter, so it is not one a read can be refused for. A screen that
        // builds its address from an empty set of parameters writes one.
        if (param.key.empty())
            continue;
        req.query_params.emplace(std::string(param.key), std::string(param.value));
    }
}

}
