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
#include "assistant_llama_stub.hpp"
#include "ores.http.api/assistant/llama.hpp"
#include <boost/json.hpp>
#include <catch2/catch_test_macros.hpp>
#include <catch2/matchers/catch_matchers_string.hpp>
#include <chrono>
#include <memory>
#include <string>

namespace {

using namespace ores::http;
using Catch::Matchers::ContainsSubstring;
using assistant::tests::drain;
using assistant::tests::llama_stub;
using namespace std::chrono_literals;

/*
 * The names in this file are prefixed because the component's test files share
 * one translation unit.
 */
assistant::retrieval assistant_one_operation() {
    assistant::retrieval r;
    r.queries = {"list currencies"};
    r.passages.push_back({.number = 1,
                          .tool = "list_currencies",
                          .area = "reference-data",
                          .entity = "currencies",
                          .summary = "List currencies",
                          .writes = false,
                          .text = "List currencies"});
    return r;
}

assistant::answer_stream assistant_stream_of(const assistant::settings& server,
                                             const assistant::retrieval& found,
                                             assistant::answer_options options = {}) {
    return assistant::answer_stream(server,
                                    found,
                                    assistant::passages_event(found, 3),
                                    "How do I list currencies?",
                                    std::chrono::steady_clock::now(),
                                    std::move(options));
}

std::uint16_t assistant_closed_port() {
    boost::asio::io_context io;
    boost::asio::ip::tcp::acceptor a(
        io, boost::asio::ip::tcp::endpoint(boost::asio::ip::make_address("127.0.0.1"), 0));
    return a.local_endpoint().port();
}

}

TEST_CASE("the_assistant_streams_the_passages_the_answer_and_then_the_citations",
          "[assistant][llama]") {
    llama_stub stub(llama_stub::mode::ready, {"Call list_currencies", " [1]", " and [7]."});
    const auto found = assistant_one_operation();
    auto s = assistant_stream_of(stub.settings(), found);

    const auto events = drain(s);

    REQUIRE(events.size() == 5);
    CHECK(events[0].name == "passages");
    CHECK_THAT(events[0].data, ContainsSubstring(R"("tool":"list_currencies")"));
    CHECK(events[1].name == "token");
    CHECK(events[1].data == R"({"text":"Call list_currencies"})");
    CHECK(events[4].name == "done");
    const auto done = boost::json::parse(events[4].data).as_object();
    CHECK(boost::json::serialize(done.at("cited")) == "[1]");
    CHECK(boost::json::serialize(done.at("dropped")) == "[7]");
    CHECK(done.at("promptTokens").to_number<int>() == 1234);
    CHECK(done.at("generatedTokens").to_number<int>() == 56);
    CHECK(done.at("finishReason").as_string() == "stop");
    CHECK(done.at("answered").as_bool());
    CHECK_FALSE(done.at("truncated").as_bool());

    const auto asked = boost::json::parse(stub.last_body()).as_object();
    CHECK_THAT(
        std::string(asked.at("messages").as_array()[1].as_object().at("content").as_string()),
        ContainsSubstring("[1] list_currencies (reads)"));
}

TEST_CASE("the_assistant_streams_the_models_reasoning_as_thought_events", "[assistant][llama]") {
    llama_stub stub(llama_stub::mode::ready, {"An answer [1]."}, {"Let me", " think."});
    const auto found = assistant_one_operation();
    auto s = assistant_stream_of(stub.settings(), found);

    const auto events = drain(s);

    REQUIRE(events.size() == 5);
    CHECK(events[1].name == "thought");
    CHECK(events[1].data == R"({"text":"Let me"})");
    CHECK(events[2].name == "thought");
    CHECK(events[3].name == "token");
}

TEST_CASE("a_model_that_only_reasons_is_not_said_to_have_answered", "[assistant][llama]") {
    llama_stub stub(llama_stub::mode::ready, {}, {"Still", " thinking."});
    const auto found = assistant_one_operation();
    auto s = assistant_stream_of(stub.settings(), found);

    const auto events = drain(s);

    REQUIRE(events.back().name == "done");
    CHECK_FALSE(boost::json::parse(events.back().data).as_object().at("answered").as_bool());
}

TEST_CASE("with_no_operation_the_model_is_told_that_none_matched", "[assistant][llama]") {
    llama_stub stub(llama_stub::mode::ready, {"No operation matched."});
    auto s = assistant_stream_of(stub.settings(), {});

    const auto events = drain(s);

    REQUIRE(events.back().name == "done");
    const auto asked = boost::json::parse(stub.last_body()).as_object();
    CHECK_THAT(
        std::string(asked.at("messages").as_array()[0].as_object().at("content").as_string()),
        ContainsSubstring("none matched"));
}

TEST_CASE("a_failure_names_the_model_server_only_when_asked_to", "[assistant][llama]") {
    assistant::settings nowhere;
    nowhere.port = assistant_closed_port();
    const auto found = assistant_one_operation();

    auto plain = assistant_stream_of(nowhere, found);
    const auto told = drain(plain);
    REQUIRE(told.back().name == "failure");
    CHECK_THAT(told.back().data, ContainsSubstring(R"("code":"not_running")"));
    CHECK_THAT(told.back().data, !ContainsSubstring("llama-server"));

    auto named = assistant_stream_of(nowhere, found, {.names_server = true});
    const auto shown = drain(named);
    CHECK_THAT(shown.back().data, ContainsSubstring("Start it with: llama-server --model"));
}

TEST_CASE("a_model_still_loading_is_told_from_one_that_answers", "[assistant][llama]") {
    llama_stub loading(llama_stub::mode::loading);
    CHECK(assistant::status(loading.settings()).state == assistant::health::loading);

    llama_stub ready(llama_stub::mode::ready);
    const auto status = assistant::status(ready.settings());
    CHECK(status.state == assistant::health::ready);
    CHECK(status.model == "qwen.gguf");
    CHECK_THAT(assistant::to_json(status), ContainsSubstring(R"("health":"ready")"));

    assistant::settings nowhere;
    nowhere.port = assistant_closed_port();
    CHECK(assistant::status(nowhere).state == assistant::health::not_running);
}

TEST_CASE("a_comment_keeps_the_stream_open_while_the_model_is_silent", "[assistant][llama]") {
    llama_stub stub(llama_stub::mode::slow, {"Late [1]."});
    const auto found = assistant_one_operation();
    auto s = assistant_stream_of(stub.settings(), found, {.heartbeat = 40ms});

    const auto events = drain(s);

    CHECK(std::ranges::any_of(events, [](const auto& e) { return e.comment; }));
    CHECK(events.back().name == "done");
}

TEST_CASE("the_assistant_reads_no_more_of_the_model_servers_line_than_its_limit",
          "[assistant][llama]") {
    llama_stub stub(llama_stub::mode::endless_line);
    const auto found = assistant_one_operation();
    auto s = assistant_stream_of(stub.settings(), found, {.names_server = true});

    const auto events = drain(s);

    REQUIRE(events.back().name == "failure");
    CHECK_THAT(events.back().data, ContainsSubstring("longer than ORE reads"));
}

TEST_CASE("an_exchange_of_a_conversation_is_stored_as_it_streams_and_settled_once",
          "[assistant][llama]") {
    llama_stub stub(llama_stub::mode::ready, {"Call it", " [1]."}, {"Let me think."});
    const auto found = assistant_one_operation();
    const auto kept = std::make_shared<assistant::tests::recorded_turns>();
    auto s = assistant_stream_of(stub.settings(),
                                 found,
                                 {.history = {{"What came first?", "This [3]."}},
                                  .usage = {.budget = 24000, .turns = 1, .bytes = 37, .dropped = 2},
                                  .sink = kept,
                                  .tenant_id = "tenant-1",
                                  .turn = "turn-1",
                                  .snapshot_every = 0ms});

    const auto events = drain(s);

    REQUIRE(events.back().name == "done");
    const auto done = boost::json::parse(events.back().data).as_object();
    CHECK(done.at("historyBudget").to_number<int>() == 24000);
    CHECK(done.at("historyTurns").to_number<int>() == 1);
    CHECK(done.at("historyBytes").to_number<int>() == 37);
    CHECK(done.at("droppedTurns").to_number<int>() == 2);

    const auto messages =
        boost::json::parse(stub.last_body()).as_object().at("messages").as_array();
    REQUIRE(messages.size() == 4);
    CHECK(messages[1].as_object().at("content").as_string() == "What came first?");
    CHECK(messages[2].as_object().at("content").as_string() == "This [cited earlier].");

    const auto writes = kept->writes();
    REQUIRE(writes.size() >= 2);
    CHECK_FALSE(writes.front().end);
    CHECK(writes.front().turn == "turn-1");
    CHECK(writes.front().thought == "Let me think.");
    REQUIRE(kept->settlements() == 1);
    const auto& last = writes.back();
    CHECK(last.end == assistant::turn_end::done);
    CHECK(last.tenant_id == "tenant-1");
    CHECK(last.answer == "Call it [1].");
    CHECK(last.thought == "Let me think.");
    CHECK(last.event == events.back().data);
}

TEST_CASE("an_exchange_the_model_server_fails_is_stored_as_failed", "[assistant][llama]") {
    assistant::settings nowhere;
    nowhere.port = assistant_closed_port();
    const auto kept = std::make_shared<assistant::tests::recorded_turns>();
    auto s = assistant_stream_of(
        nowhere, assistant_one_operation(), {.sink = kept, .tenant_id = "t", .turn = "turn-2"});

    const auto events = drain(s);

    REQUIRE(events.back().name == "failure");
    REQUIRE(kept->settlements() == 1);
    CHECK(kept->settled()->end == assistant::turn_end::failed);
    CHECK(kept->settled()->event == events.back().data);
}

TEST_CASE("a_client_that_leaves_ends_the_exchange_as_stopped_with_what_was_written",
          "[assistant][llama]") {
    llama_stub stub(llama_stub::mode::slow, {"First", " second", " third", " fourth"});
    const auto kept = std::make_shared<assistant::tests::recorded_turns>();
    boost::asio::io_context io;
    {
        const auto found = assistant_one_operation();
        auto s = std::make_unique<assistant::answer_stream>(
            stub.settings(),
            found,
            assistant::passages_event(found, 3),
            "How do I list currencies?",
            std::chrono::steady_clock::now(),
            assistant::answer_options{.sink = kept, .tenant_id = "t", .turn = "turn-3"});
        auto seen = boost::asio::co_spawn(
            io,
            [&]() -> boost::asio::awaitable<void> {
                std::string out;
                std::vector<char> buffer(256);
                while (out.find("event: token") == std::string::npos) {
                    const auto n = co_await s->read(std::span(buffer));
                    out.append(buffer.data(), n);
                }
                s.reset();
            },
            boost::asio::use_future);
        io.run();
        seen.get();
    }

    REQUIRE(kept->settlements() == 1);
    const auto last = *kept->settled();
    CHECK(last.end == assistant::turn_end::stopped);
    CHECK(last.turn == "turn-3");
    CHECK_THAT(last.answer, ContainsSubstring("First"));
    CHECK_THAT(last.answer, !ContainsSubstring("fourth"));
    CHECK(last.event.empty());
}

TEST_CASE("an_exchange_whose_stream_never_started_is_stored_as_stopped", "[assistant][llama]") {
    const auto kept = std::make_shared<assistant::tests::recorded_turns>();
    {
        assistant::settings nowhere;
        auto s = assistant_stream_of(
            nowhere, assistant_one_operation(), {.sink = kept, .tenant_id = "t", .turn = "turn-4"});
    }
    REQUIRE(kept->settlements() == 1);
    CHECK(kept->settled()->end == assistant::turn_end::stopped);
    CHECK(kept->settled()->turn == "turn-4");
}
