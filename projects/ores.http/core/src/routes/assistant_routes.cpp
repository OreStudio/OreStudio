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

/// How long a question waits for the writes before it to be stored.
constexpr auto stored_wait = std::chrono::seconds(2);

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

/*
 * A conversation belongs to a person acting for a party in a tenant. A caller
 * without a tenant has no conversations, so there is no owner to answer for.
 */
std::optional<iam::repository::assistant_owner>
assistant_owner_of(const domain::http_request& req) {
    if (!req.authenticated_user || !req.authenticated_user->tenant_id ||
        req.authenticated_user->tenant_id->empty() || req.authenticated_user->subject.empty())
        return std::nullopt;
    return iam::repository::assistant_owner{.tenant_id = *req.authenticated_user->tenant_id,
                                            .account_id = req.authenticated_user->subject,
                                            .party_id =
                                                req.authenticated_user->party_id.value_or("")};
}

domain::http_response assistant_no_owner() {
    return assistant_refused(domain::http_status::forbidden,
                             "no-tenant",
                             "Sign in to a tenant to talk to the assistant.");
}

// Another person's conversation is answered as an absent one is, so an id tells nothing.
domain::http_response assistant_no_conversation() {
    return assistant_refused(
        domain::http_status::not_found, "not-found", "You have no such conversation.");
}

boost::json::object
assistant_summary_json(const iam::repository::assistant_conversation_summary& c) {
    return {
        {"id", c.id}, {"title", c.title}, {"createdAt", c.created_at}, {"updatedAt", c.updated_at}};
}

/// A stored event, or null: the store holds the stream's own JSON, or nothing.
boost::json::value assistant_stored_event(const std::string& text) {
    if (text.empty())
        return nullptr;
    boost::system::error_code unreadable;
    auto doc = boost::json::parse(text, unreadable);
    return unreadable ? boost::json::value(nullptr) : doc;
}

domain::http_response assistant_private_json(const boost::json::value& body) {
    auto response = domain::http_response::json(boost::json::serialize(body));
    response.headers["Cache-Control"] = "no-store";
    return response;
}

}

assistant_routes::assistant_routes(assistant::settings server,
                                   std::shared_ptr<const mcp::operation_catalogue> catalogue,
                                   std::shared_ptr<const conversations> kept,
                                   std::shared_ptr<assistant::turn_sink> sink,
                                   std::size_t most_streams)
    : server_(std::move(server))
    , catalogue_(std::move(catalogue))
    , kept_(std::move(kept))
    , sink_(std::move(sink))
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

domain::http_response assistant_routes::create(const domain::http_request& req) {
    const auto who = assistant_owner_of(req);
    if (!who)
        return assistant_no_owner();
    auto response = assistant_private_json(boost::json::object{{"id", kept_->create(*who)}});
    response.status = domain::http_status::created;
    return response;
}

domain::http_response assistant_routes::list(const domain::http_request& req) {
    const auto who = assistant_owner_of(req);
    if (!who)
        return assistant_no_owner();
    boost::json::array out;
    for (const auto& c : kept_->list(*who))
        out.push_back(assistant_summary_json(c));
    return assistant_private_json(boost::json::object{{"conversations", std::move(out)}});
}

domain::http_response assistant_routes::show(const domain::http_request& req) {
    const auto who = assistant_owner_of(req);
    if (!who)
        return assistant_no_owner();
    const auto page = kept_->find(*who, req.get_path_param("conversation"));
    if (!page)
        return assistant_no_conversation();
    boost::json::array turns;
    for (const auto& t : page->turns)
        turns.push_back(boost::json::object{{"id", t.id},
                                            {"ord", t.ord},
                                            {"question", t.question},
                                            {"askedAt", t.asked_at},
                                            {"retrieval", assistant_stored_event(t.retrieval)},
                                            {"answer", t.answer},
                                            {"thought", t.thought},
                                            {"status", t.status},
                                            {"done", assistant_stored_event(t.done)},
                                            {"failure", assistant_stored_event(t.failure)},
                                            {"model", t.model}});
    auto out = assistant_summary_json(page->summary);
    out["turns"] = std::move(turns);
    return assistant_private_json(out);
}

domain::http_response assistant_routes::remove(const domain::http_request& req) {
    const auto who = assistant_owner_of(req);
    if (!who)
        return assistant_no_owner();
    if (!kept_->remove(*who, req.get_path_param("conversation")))
        return assistant_no_conversation();
    domain::http_response response;
    response.status = domain::http_status::no_content;
    return response;
}

domain::http_response assistant_routes::ask(const domain::http_request& req) {
    const auto asked = std::chrono::steady_clock::now();
    const auto who = assistant_owner_of(req);
    if (!who)
        return assistant_no_owner();
    const auto conversation = req.get_path_param("conversation");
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

    // The answer before this question may have ended a moment ago, and it is
    // stored by the writer's thread: the history must hold it.
    sink_->wait_stored(stored_wait);
    const auto state = kept_->state(*who, conversation, assistant::history_turn_limit);
    if (!state)
        return assistant_no_conversation();

    // The operations this caller may call, and no other: the model is never
    // told of an operation the person could not reach themselves.
    const auto found = assistant::retrieve(
        *question,
        [&](const std::string& words) {
            return catalogue_->search(words, hits_per_search, [&](const mcp::operation& op) {
                return mcp::catalogue_tools::reaches(req, op);
            });
        },
        state->last_question);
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

    // The history takes what the question and its operations leave of the context.
    const auto alone = assistant::prompt_for(*question, found.passages);
    std::vector<assistant::prior_exchange> answered;
    answered.reserve(state->answered.size());
    for (const auto& e : state->answered)
        answered.push_back({e.question, e.answer});
    assistant::history_usage usage;
    usage.budget = static_cast<std::uint32_t>(
        assistant::history_budget(server_.context_tokens, alone.system.size() + alone.user.size()));
    auto history = assistant::history_window(answered, assistant::history_turn_limit, usage.budget);
    usage.turns = static_cast<std::uint32_t>(history.size());
    usage.bytes = assistant::history_bytes(history);
    // The count and the exchanges come from two reads, so the count may be the smaller.
    usage.dropped = state->answered_in_all - std::min(state->answered_in_all, usage.turns);

    const auto passages = assistant::passages_json(found, retrieval_ms);
    const auto turn = kept_->begin_turn(*who,
                                        conversation,
                                        *question,
                                        assistant::title_of(*question),
                                        passages,
                                        assistant::file_name(server_.model));
    if (!turn)
        return assistant_no_conversation();

    response.body_awaitable = std::make_shared<assistant::answer_stream>(
        server_,
        found,
        assistant::event("passages", passages),
        *question,
        asked,
        assistant::answer_options{.names_server = assistant_runs_the_deployment(req),
                                  .slot = std::move(slot),
                                  .history = std::move(history),
                                  .usage = usage,
                                  .sink = sink_,
                                  .tenant_id = who->tenant_id,
                                  .turn = turn->id});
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

    const auto collection = "/api/assistant/conversations";
    const auto one = "/api/assistant/conversations/{conversation}";

    const auto create_route =
        router->post(collection)
            .catalogue("web_post_assistant_conversation", "operations", "assistant", true)
            .no_body()
            .summary("Open a conversation with the assistant")
            .description("Makes an empty conversation for the caller and answers its id.")
            .tags({"operations"})
            .auth_required()
            .handler(
                [this](const domain::http_request& req)
                    -> boost::asio::awaitable<domain::http_response> { co_return create(req); })
            .build();
    router->add_route(create_route);
    registry->register_route(create_route);

    const auto list_route =
        router->get(collection)
            .catalogue("web_get_assistant_conversations", "operations", "assistant", false)
            .summary("List the caller's conversations with the assistant")
            .description("The caller's conversations for the party they act for, the one last "
                         "asked in first.")
            .tags({"operations"})
            .auth_required()
            .handler([this](const domain::http_request& req)
                         -> boost::asio::awaitable<domain::http_response> { co_return list(req); })
            .build();
    router->add_route(list_route);
    registry->register_route(list_route);

    const auto show_route =
        router->get(one)
            .catalogue("web_get_assistant_conversation", "operations", "assistant", false)
            .summary("Show a conversation with the assistant")
            .description("One conversation of the caller with its exchanges, oldest first. An "
                         "exchange holds the events its stream sent.")
            .tags({"operations"})
            .auth_required()
            .handler([this](const domain::http_request& req)
                         -> boost::asio::awaitable<domain::http_response> { co_return show(req); })
            .build();
    router->add_route(show_route);
    registry->register_route(show_route);

    const auto remove_route =
        router->delete_(one)
            .catalogue("web_delete_assistant_conversation", "operations", "assistant", true)
            .no_body()
            .summary("Delete a conversation with the assistant")
            .description("Deletes one conversation of the caller and its exchanges.")
            .tags({"operations"})
            .auth_required()
            .handler(
                [this](const domain::http_request& req)
                    -> boost::asio::awaitable<domain::http_response> { co_return remove(req); })
            .build();
    router->add_route(remove_route);
    registry->register_route(remove_route);

    const auto ask_route =
        router->post("/api/assistant/conversations/{conversation}/answer")
            .catalogue("web_post_assistant_answer", "operations", "assistant", true)
            .json_body()
            .transport()
            .summary("Ask the assistant")
            .description(
                "A question about what the caller can do in ORE, asked in a conversation and "
                "answered from the operations the caller may call, as server-sent events: "
                "passages once, then thought and token for each piece the model writes, then "
                "done with the citations and the context used, or failure. A line that begins "
                "with a colon is a comment that keeps the stream open. The model is given the "
                "conversation's newest answered exchanges, and the exchange is stored. No "
                "operation is called.")
            .tags({"operations"})
            .auth_required()
            .handler([this](const domain::http_request& req)
                         -> boost::asio::awaitable<domain::http_response> { co_return ask(req); })
            .build();
    router->add_route(ask_route);
    registry->register_route(ask_route);
}

}
