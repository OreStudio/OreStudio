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
#include "../../api/tests/assistant_llama_stub.hpp"
#include "ores.http.core/routes/assistant_routes.hpp"
#include "test_suite.hpp"
#include <boost/asio/co_spawn.hpp>
#include <boost/asio/io_context.hpp>
#include <boost/asio/ip/tcp.hpp>
#include <boost/asio/use_future.hpp>
#include <boost/json.hpp>
#include <catch2/catch_test_macros.hpp>
#include <catch2/matchers/catch_matchers_string.hpp>
#include <memory>
#include <mutex>
#include <optional>
#include <span>
#include <string>
#include <thread>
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

using ores::iam::repository::assistant_owner;

/// The conversations, held in memory, with the writes a stream records applied at once.
class assistant_test_book final : public ores::iam::repository::assistant_conversations,
                                  public ores::http::assistant::turn_sink {
public:
    struct kept_conversation {
        assistant_owner owner;
        ores::iam::repository::assistant_conversation_page page;
    };

    std::string create(const assistant_owner& who) const override {
        const std::lock_guard lock(mutex_);
        kept_conversation c;
        c.owner = who;
        c.page.summary.id = "conversation-" + std::to_string(all_.size() + 1);
        all_.push_back(c);
        return all_.back().page.summary.id;
    }
    std::vector<ores::iam::repository::assistant_conversation_summary>
    list(const assistant_owner& who) const override {
        const std::lock_guard lock(mutex_);
        std::vector<ores::iam::repository::assistant_conversation_summary> out;
        for (const auto& c : all_)
            if (owns(who, c))
                out.push_back(c.page.summary);
        return out;
    }
    std::optional<ores::iam::repository::assistant_conversation_page>
    find(const assistant_owner& who, const std::string& conversation) const override {
        const std::lock_guard lock(mutex_);
        const auto* c = owned(who, conversation);
        return c ? std::optional(c->page) : std::nullopt;
    }
    bool remove(const assistant_owner& who, const std::string& conversation) const override {
        const std::lock_guard lock(mutex_);
        return std::erase_if(all_, [&](const kept_conversation& c) {
                   return owns(who, c) && c.page.summary.id == conversation;
               }) > 0;
    }
    std::optional<ores::iam::repository::assistant_conversation_state>
    state(const assistant_owner& who,
          const std::string& conversation,
          std::size_t most_answered) const override {
        const std::lock_guard lock(mutex_);
        const auto* c = owned(who, conversation);
        if (!c)
            return std::nullopt;
        ores::iam::repository::assistant_conversation_state out;
        for (const auto& t : c->page.turns) {
            out.last_question = t.question;
            if (t.status == done && !t.answer.empty()) {
                ++out.answered_in_all;
                out.answered.push_back({t.question, t.answer});
            }
        }
        if (out.answered.size() > most_answered)
            out.answered.erase(out.answered.begin(), out.answered.end() - most_answered);
        return out;
    }
    std::optional<ores::iam::repository::assistant_begun_turn>
    begin_turn(const assistant_owner& who,
               const std::string& conversation,
               const std::string& question,
               const std::string& title,
               const std::string& retrieval,
               const std::string& model) const override {
        const std::lock_guard lock(mutex_);
        auto* c = owned(who, conversation);
        if (!c)
            return std::nullopt;
        if (c->page.summary.title.empty())
            c->page.summary.title = title;
        const auto ord = static_cast<int>(c->page.turns.size()) + 1;
        c->page.turns.push_back({.id = c->page.summary.id + "-turn-" + std::to_string(ord),
                                 .ord = ord,
                                 .question = question,
                                 .retrieval = retrieval,
                                 .status = std::string(streaming),
                                 .model = model});
        return ores::iam::repository::assistant_begun_turn{c->page.turns.back().id, ord};
    }
    void save_partial(const std::string&,
                      const std::string& turn,
                      const std::string& answer,
                      const std::string& thought) const override {
        const std::lock_guard lock(mutex_);
        if (auto* t = turn_of(turn)) {
            t->answer = answer;
            t->thought = thought;
        }
    }
    void finish(const std::string&,
                const std::string& turn,
                std::string_view status,
                const std::string& answer,
                const std::string& thought,
                const std::string& done_event,
                const std::string& failure_event) const override {
        const std::lock_guard lock(mutex_);
        auto* t = turn_of(turn);
        if (!t || t->status != streaming)
            return;
        t->status = std::string(status);
        t->answer = answer;
        t->thought = thought;
        t->done = done_event;
        t->failure = failure_event;
    }
    void wait_stored(std::chrono::milliseconds) override {}
    void record(ores::http::assistant::turn_write w) noexcept override {
        if (!w.end) {
            save_partial(w.tenant_id, w.turn, w.answer, w.thought);
            return;
        }
        using ores::http::assistant::turn_end;
        finish(w.tenant_id,
               w.turn,
               ores::http::assistant::to_string(*w.end),
               w.answer,
               w.thought,
               *w.end == turn_end::done ? w.event : std::string{},
               *w.end == turn_end::failed ? w.event : std::string{});
    }

    /// Settles an exchange as answered, as a model that answered would have.
    void answer(const std::string& conversation, const std::string& text) {
        const std::lock_guard lock(mutex_);
        for (auto& c : all_)
            if (c.page.summary.id == conversation) {
                c.page.turns.back().status = std::string(done);
                c.page.turns.back().answer = text;
            }
    }

private:
    static bool owns(const assistant_owner& who, const kept_conversation& c) {
        return c.owner.tenant_id == who.tenant_id && c.owner.account_id == who.account_id &&
               c.owner.party_id == who.party_id;
    }
    kept_conversation* owned(const assistant_owner& who, const std::string& conversation) const {
        for (auto& c : all_)
            if (owns(who, c) && c.page.summary.id == conversation)
                return &c;
        return nullptr;
    }
    ores::iam::repository::assistant_stored_turn* turn_of(const std::string& turn) const {
        for (auto& c : all_)
            for (auto& t : c.page.turns)
                if (t.id == turn)
                    return &t;
        return nullptr;
    }

    mutable std::mutex mutex_;
    mutable std::vector<kept_conversation> all_;
};

/// The routes over a model server and an empty book.
struct assistant_test_desk final {
    explicit assistant_test_desk(ores::http::assistant::settings server = assistant_test_nowhere(),
                                 std::size_t most_streams = 2)
        : book(std::make_shared<assistant_test_book>())
        , routes(std::move(server), assistant_test_catalogue(), book, book, most_streams) {}

    std::shared_ptr<assistant_test_book> book;
    assistant_routes routes;
};

struct assistant_test_person final {
    std::string account = "person-1";
    std::string party = "party-1";
    std::string tenant = "tenant-1";
    std::vector<std::string> permissions;
};

http_request assistant_test_request(const assistant_test_person& who,
                                    std::string conversation = {},
                                    std::string body = {}) {
    http_request req;
    ores::security::jwt::jwt_claims claims;
    claims.subject = who.account;
    claims.roles = who.permissions;
    if (!who.tenant.empty())
        claims.tenant_id = who.tenant;
    if (!who.party.empty())
        claims.party_id = who.party;
    req.authenticated_user = claims;
    req.body = std::move(body);
    if (!conversation.empty())
        req.path_params["conversation"] = std::move(conversation);
    return req;
}

/// Opens a conversation for a person and returns its id.
std::string assistant_test_open(assistant_test_desk& desk, const assistant_test_person& who) {
    const auto made = desk.routes.create(assistant_test_request(who));
    REQUIRE(made.status == http_status::created);
    return std::string(boost::json::parse(made.body).as_object().at("id").as_string());
}

http_request
assistant_test_question(const assistant_test_person& who,
                        const std::string& conversation,
                        const std::string& question = "How do I list the currencies?") {
    return assistant_test_request(
        who, conversation, boost::json::serialize(boost::json::object{{"question", question}}));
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
    assistant_test_desk desk;
    const assistant_test_person me;
    const auto mine = assistant_test_open(desk, me);

    CHECK(desk.routes.ask(assistant_test_request(me, mine, "")).status == http_status::bad_request);
    CHECK(desk.routes.ask(assistant_test_question(me, mine, "  ")).status ==
          http_status::bad_request);
    CHECK(desk.routes.ask(assistant_test_question(me, mine, std::string(2001, 'a'))).status ==
          http_status::bad_request);
    CHECK(desk.book->find({me.tenant, me.account, me.party}, mine)->turns.empty());
}

TEST_CASE("the_assistant_hands_the_model_only_the_operations_the_caller_may_call",
          "[assistant_routes]") {
    assistant_test_desk desk;
    const assistant_test_person reader{.permissions = {"refdata::currencies:read"}};
    const assistant_test_person other{.account = "person-2",
                                      .permissions = {"refdata::countries:read"}};

    const auto permitted =
        desk.routes.ask(assistant_test_question(reader, assistant_test_open(desk, reader)));
    REQUIRE(permitted.status == http_status::ok);
    CHECK(permitted.content_type == "text/event-stream");
    const auto seen = assistant_test_drain(permitted);
    CHECK_THAT(seen, ContainsSubstring(R"("tool":"list_currencies")"));
    CHECK_THAT(seen, !ContainsSubstring("list_countries"));
    CHECK_THAT(seen, ContainsSubstring("event: failure"));
    CHECK_THAT(seen, !ContainsSubstring("llama-server"));

    const auto unlike = assistant_test_drain(
        desk.routes.ask(assistant_test_question(other, assistant_test_open(desk, other))));
    CHECK_THAT(unlike, !ContainsSubstring("list_currencies"));
    CHECK_THAT(unlike, ContainsSubstring(R"("tool":"list_countries")"));
}

TEST_CASE("a_question_past_the_last_place_is_refused_until_a_stream_ends", "[assistant_routes]") {
    assistant_test_desk desk(assistant_test_nowhere(), 1);
    const assistant_test_person me;
    const assistant_test_person other{.account = "person-2"};
    const auto mine = assistant_test_open(desk, me);
    const auto theirs = assistant_test_open(desk, other);

    auto first = desk.routes.ask(assistant_test_question(me, mine));
    REQUIRE(first.status == http_status::ok);
    CHECK(desk.routes.ask(assistant_test_question(other, theirs)).status ==
          http_status::service_unavailable);

    first = http_response{};
    CHECK(desk.routes.ask(assistant_test_question(other, theirs)).status == http_status::ok);
}

TEST_CASE("a_person_holds_one_stream_at_a_time", "[assistant_routes]") {
    assistant_test_desk desk(assistant_test_nowhere(), 4);
    const assistant_test_person me;
    const assistant_test_person other{.account = "person-2"};
    const auto mine = assistant_test_open(desk, me);

    auto first = desk.routes.ask(assistant_test_question(me, mine));
    REQUIRE(first.status == http_status::ok);
    CHECK(desk.routes.ask(assistant_test_question(me, mine)).status ==
          http_status::too_many_requests);
    CHECK(
        desk.routes.ask(assistant_test_question(other, assistant_test_open(desk, other))).status ==
        http_status::ok);

    first = http_response{};
    CHECK(desk.routes.ask(assistant_test_question(me, mine)).status == http_status::ok);
}

TEST_CASE("a_conversation_is_read_asked_in_and_deleted_by_its_owner_alone", "[assistant_routes]") {
    assistant_test_desk desk;
    const assistant_test_person me;
    const auto mine = assistant_test_open(desk, me);
    const std::vector<assistant_test_person> others{
        {.account = "person-2"}, {.party = "party-2"}, {.tenant = "tenant-2"}};

    for (const auto& other : others) {
        CHECK(desk.routes.show(assistant_test_request(other, mine)).status ==
              http_status::not_found);
        CHECK(desk.routes.ask(assistant_test_question(other, mine)).status ==
              http_status::not_found);
        CHECK(desk.routes.remove(assistant_test_request(other, mine)).status ==
              http_status::not_found);
        CHECK(desk.routes.list(assistant_test_request(other)).body == R"({"conversations":[]})");
        // A question that was refused holds no place, so the next one is heard.
        CHECK(desk.routes.ask(assistant_test_question(other, mine)).status ==
              http_status::not_found);
    }

    CHECK(desk.routes.show(assistant_test_request(me, mine)).status == http_status::ok);
    CHECK_THAT(desk.routes.list(assistant_test_request(me)).body, ContainsSubstring(mine));
    CHECK(desk.routes.remove(assistant_test_request(me, mine)).status == http_status::no_content);
    CHECK(desk.routes.show(assistant_test_request(me, mine)).status == http_status::not_found);
    CHECK(desk.routes.remove(assistant_test_request(me, mine)).status == http_status::not_found);
}

TEST_CASE("a_caller_without_a_tenant_has_no_conversations", "[assistant_routes]") {
    assistant_test_desk desk;
    const assistant_test_person nobody{.tenant = ""};

    CHECK(desk.routes.create(assistant_test_request(nobody)).status == http_status::forbidden);
    CHECK(desk.routes.list(assistant_test_request(nobody)).status == http_status::forbidden);
    CHECK(desk.routes.show(assistant_test_request(nobody, "any")).status == http_status::forbidden);
    CHECK(desk.routes.remove(assistant_test_request(nobody, "any")).status ==
          http_status::forbidden);
    CHECK(desk.routes.ask(assistant_test_question(nobody, "any")).status == http_status::forbidden);
}

TEST_CASE("a_question_opens_an_exchange_that_its_stream_settles", "[assistant_routes]") {
    assistant_test_desk desk;
    const assistant_test_person me{.permissions = {"refdata::currencies:read"}};
    const auto mine = assistant_test_open(desk, me);
    const auto shown = [&] {
        const auto reply = desk.routes.show(assistant_test_request(me, mine));
        CHECK(reply.headers.at("Cache-Control") == "no-store");
        return boost::json::parse(reply.body).as_object();
    };

    const auto reply = desk.routes.ask(assistant_test_question(me, mine));
    auto page = shown();
    CHECK(page.at("title").as_string() == "How do I list the currencies?");
    REQUIRE(page.at("turns").as_array().size() == 1);
    auto turn = page.at("turns").as_array()[0].as_object();
    CHECK(turn.at("ord").to_number<int>() == 1);
    CHECK(turn.at("status").as_string() == "streaming");
    CHECK(turn.at("question").as_string() == "How do I list the currencies?");
    CHECK(turn.at("retrieval")
              .as_object()
              .at("passages")
              .as_array()[0]
              .as_object()
              .at("tool")
              .as_string() == "list_currencies");
    CHECK(turn.at("done").is_null());
    CHECK(turn.at("failure").is_null());

    const auto seen = assistant_test_drain(reply);
    turn = shown().at("turns").as_array()[0].as_object();
    CHECK(turn.at("status").as_string() == "failed");
    CHECK(turn.at("failure").as_object().at("code").as_string() == "not_running");
    CHECK_THAT(seen, ContainsSubstring(boost::json::serialize(turn.at("failure"))));
}

TEST_CASE("a_client_that_leaves_before_the_answer_ends_the_exchange_as_stopped",
          "[assistant_routes]") {
    assistant_test_desk desk;
    const assistant_test_person me;
    const auto mine = assistant_test_open(desk, me);

    {
        const auto left = desk.routes.ask(assistant_test_question(me, mine));
    }

    const auto page = desk.book->find({me.tenant, me.account, me.party}, mine);
    REQUIRE(page->turns.size() == 1);
    CHECK(page->turns[0].status == "stopped");
}

TEST_CASE("the_model_is_given_the_newest_answered_exchanges_and_told_how_many_were_left_out",
          "[assistant_routes]") {
    ores::http::assistant::tests::llama_stub stub(
        ores::http::assistant::tests::llama_stub::mode::ready, {"Call list_currencies [1]."});
    assistant_test_desk desk(stub.settings());
    const assistant_test_person me{.permissions = {"refdata::currencies:read"}};
    const auto mine = assistant_test_open(desk, me);
    const assistant_owner owner{me.tenant, me.account, me.party};

    for (int i = 1; i <= 10; ++i) {
        const auto asked = "Earlier question " + std::to_string(i);
        REQUIRE(desk.book->begin_turn(owner, mine, asked, asked, "", "model"));
        desk.book->answer(mine, "Earlier answer " + std::to_string(i) + " [1].");
    }
    REQUIRE(desk.book->begin_turn(owner, mine, "How do I list the currencies?", "", "", "model"));

    const auto seen =
        assistant_test_drain(desk.routes.ask(assistant_test_question(me, mine, "and why?")));

    // The follow-up has no content words, so it is searched with the question before it.
    CHECK_THAT(seen, ContainsSubstring(R"("tool":"list_currencies")"));
    CHECK_THAT(seen, ContainsSubstring(R"("historyTurns":8)"));
    CHECK_THAT(seen, ContainsSubstring(R"("droppedTurns":2)"));
    const auto messages =
        boost::json::parse(stub.last_body()).as_object().at("messages").as_array();
    REQUIRE(messages.size() == 18);
    CHECK(messages[1].as_object().at("content").as_string() == "Earlier question 3");
    CHECK(messages[16].as_object().at("content").as_string() ==
          "Earlier answer 10 [cited earlier].");
    CHECK_THAT(std::string(messages[17].as_object().at("content").as_string()),
               ContainsSubstring("Question: and why?"));

    const auto page = desk.book->find(owner, mine);
    CHECK(page->turns.back().status == "done");
    CHECK(page->turns.back().answer == "Call list_currencies [1].");
    CHECK(page->turns.back().model == "qwen.gguf");
    CHECK_THAT(page->turns.back().done, ContainsSubstring(R"("cited":[1])"));
}

TEST_CASE("a_question_asked_as_the_answer_before_it_ends_reads_that_answer", "[assistant_routes]") {
    using ores::http::assistant::tests::llama_stub;
    llama_stub stub(llama_stub::mode::ready, {"Call list_currencies [1]."});
    const auto book = std::make_shared<assistant_test_book>();
    // A store that is slow, as a database is, behind the thread that writes to it.
    const auto writer = std::make_shared<ores::http::assistant::turn_writer>(
        [book](const ores::http::assistant::turn_write& w) {
            std::this_thread::sleep_for(std::chrono::milliseconds(150));
            book->record(w);
        });
    assistant_routes routes(stub.settings(), assistant_test_catalogue(), book, writer);
    const assistant_test_person me{.permissions = {"refdata::currencies:read"}};
    const auto made = routes.create(assistant_test_request(me));
    const std::string mine(boost::json::parse(made.body).as_object().at("id").as_string());

    const auto first = assistant_test_drain(routes.ask(assistant_test_question(me, mine)));
    REQUIRE_THAT(first, ContainsSubstring("event: done"));
    const auto second =
        assistant_test_drain(routes.ask(assistant_test_question(me, mine, "and why?")));

    CHECK_THAT(second, ContainsSubstring(R"("historyTurns":1)"));
}

TEST_CASE("only_an_administrator_is_told_where_the_model_server_is", "[assistant_routes]") {
    assistant_test_desk desk;
    const auto told = [&](std::vector<std::string> roles) {
        // The request outlives the coroutine that reads it, as it does in a session.
        const auto request = assistant_test_request({.permissions = std::move(roles)});
        boost::asio::io_context io;
        auto answer =
            boost::asio::co_spawn(io, desk.routes.status(request), boost::asio::use_future);
        io.run();
        return answer.get().body;
    };

    const auto member = told({"refdata::currencies:read"});
    CHECK_THAT(member, ContainsSubstring(R"("health":"not_running")"));
    CHECK_THAT(member, ContainsSubstring(R"("start":"")"));

    CHECK_THAT(told({"TenantAdmin"}), ContainsSubstring("llama-server --model"));
}
