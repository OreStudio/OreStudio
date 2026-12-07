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
#include "ores.http.api/assistant/answer.hpp"
#include "ores.http.api/mcp/catalogue_tools.hpp"
#include "ores.http.api/net/record_routes.hpp"
#include <boost/json.hpp>
#include <algorithm>
#include <chrono>
#include <optional>
#include <utility>

namespace ores::http::server::routes {

using namespace ores::logging;

namespace {

/// How many operations one search hands back.
constexpr std::size_t hits_per_search = 6;

/*
 * The address of the model server and the command that starts it are for
 * whoever runs the deployment, so only an administrator is told them.
 */
bool assistant_runs_the_deployment(const domain::http_request& req) {
    if (!req.authenticated_user)
        return false;
    return std::ranges::any_of(req.authenticated_user->roles, [](const std::string& role) {
        return role == "TenantAdmin" || role == "SuperAdmin";
    });
}

std::optional<std::string> assistant_question_of(const std::string& body) {
    boost::system::error_code unreadable;
    const auto doc = boost::json::parse(body, unreadable);
    if (unreadable || !doc.is_object())
        return std::nullopt;
    const auto* question = doc.as_object().if_contains("question");
    if (!question || !question->is_string())
        return std::nullopt;
    std::string text(question->as_string());
    if (text.find_first_not_of(" \t\r\n") == std::string::npos ||
        text.size() > assistant::question_limit)
        return std::nullopt;
    return text;
}

domain::http_response
assistant_refused(domain::http_status status, std::string code, std::string message) {
    return http::net::record_routes::answer({status, std::move(code), std::move(message)});
}

}

assistant_routes::assistant_routes(assistant::settings server,
                                   std::shared_ptr<const mcp::operation_catalogue> catalogue,
                                   std::size_t most_streams)
    : server_(std::move(server))
    , catalogue_(std::move(catalogue))
    , most_streams_(most_streams)
    , places_(std::make_shared<places>()) {}

boost::asio::awaitable<domain::http_response>
assistant_routes::status(const domain::http_request& req) {
    auto now = co_await assistant::status_of(server_);
    if (!assistant_runs_the_deployment(req)) {
        now.server.clear();
        now.start.clear();
        now.detail.clear();
    }
    auto response = domain::http_response::json(assistant::to_json(now));
    response.headers["Cache-Control"] = "no-store";
    co_return response;
}

domain::http_response assistant_routes::ask(const domain::http_request& req) {
    const auto asked = std::chrono::steady_clock::now();
    const auto question = assistant_question_of(req.body);
    if (!question)
        return assistant_refused(domain::http_status::bad_request,
                                 "invalid-request",
                                 "State a question of at most 2000 bytes.");

    /*
     * A question past the last place is refused at once and not queued behind
     * an answer that may take a minute. One person holds one place, so nobody
     * can take them all.
     */
    const auto person = req.authenticated_user ? req.authenticated_user->subject : std::string{};
    {
        const std::lock_guard lock(places_->mutex);
        if (places_->holders.contains(person))
            return assistant_refused(domain::http_status::too_many_requests,
                                     "busy",
                                     "The assistant is still answering your last question.");
        if (places_->open >= most_streams_)
            return assistant_refused(domain::http_status::service_unavailable,
                                     "busy",
                                     "The assistant is answering other questions. Ask again soon.");
        ++places_->open;
        places_->holders.insert(person);
    }
    assistant::stream_slot slot(nullptr, [held = places_, person](void*) {
        const std::lock_guard lock(held->mutex);
        --held->open;
        held->holders.erase(person);
    });

    // The operations this caller may call, and no other: the model is never
    // told of an operation the person could not reach themselves.
    const auto found = assistant::retrieve(*question, [&](const std::string& words) {
        return catalogue_->search(words, hits_per_search, [&](const mcp::operation& op) {
            return mcp::catalogue_tools::reaches(req, op);
        });
    });
    const auto retrieval_ms =
        static_cast<std::uint32_t>(std::chrono::duration_cast<std::chrono::milliseconds>(
                                       std::chrono::steady_clock::now() - asked)
                                       .count());
    ORES_LOG_SEV(lg(), info) << "An assistant question searched " << found.queries.size()
                             << " times and found " << found.passages.size() << " operations";

    domain::http_response response;
    response.status = domain::http_status::ok;
    response.content_type = "text/event-stream";
    // A proxy that buffers would hold the answer until it ended, and a cache
    // would give one person's answer to another.
    response.headers["Cache-Control"] = "no-store";
    response.headers["X-Accel-Buffering"] = "no";
    auto frame = assistant::passages_event(found, retrieval_ms);
    response.body_awaitable = std::make_shared<assistant::answer_stream>(
        server_,
        found,
        std::move(frame),
        *question,
        asked,
        assistant::answer_options{.names_server = assistant_runs_the_deployment(req),
                                  .slot = std::move(slot)});
    return response;
}

void assistant_routes::register_routes(
    const std::shared_ptr<http::net::router>& router,
    const std::shared_ptr<http::openapi::endpoint_registry>& registry) {
    const auto status_route =
        router->get("/api/assistant")
            .catalogue("web_get_assistant", "operations", "assistant", false)
            .summary("Show the assistant's model")
            .description("The model the assistant answers with and whether its server answers. "
                         "An administrator is also told the server's address and how to start it.")
            .tags({"operations"})
            .auth_required()
            .handler([this](const domain::http_request& req) { return status(req); })
            .build();
    router->add_route(status_route);
    registry->register_route(status_route);

    const auto ask_route =
        router->post("/api/assistant/answer")
            .catalogue("web_post_assistant_answer", "operations", "assistant", false)
            .json_body()
            .transport()
            .summary("Ask the assistant")
            .description(
                "A question about what the caller can do in ORE, answered from the operations "
                "the caller may call, as server-sent events: passages once, then thought and "
                "token for each piece the model writes, then done with the citations and the "
                "context used, or failure. A line that begins with a colon is a comment that "
                "keeps the stream open. Nothing is called.")
            .tags({"operations"})
            .auth_required()
            .handler([this](const domain::http_request& req)
                         -> boost::asio::awaitable<domain::http_response> { co_return ask(req); })
            .build();
    router->add_route(ask_route);
    registry->register_route(ask_route);
}

}
