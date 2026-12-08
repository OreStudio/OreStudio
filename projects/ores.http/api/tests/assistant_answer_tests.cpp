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
#include "ores.http.api/assistant/answer.hpp"
#include <boost/json.hpp>
#include <algorithm>
#include <catch2/catch_test_macros.hpp>
#include <catch2/matchers/catch_matchers_string.hpp>
#include <map>
#include <string>
#include <vector>

namespace {

using namespace ores::http;
using Catch::Matchers::ContainsSubstring;

/*
 * The names in this file are prefixed because the component's test files share
 * one translation unit.
 */
mcp::operation assistant_operation(std::string tool, std::string summary, bool writes = false) {
    mcp::operation op;
    op.tool = std::move(tool);
    op.area = "reference-data";
    op.entity = "currencies";
    op.summary = std::move(summary);
    op.description = op.summary;
    op.writes = writes;
    return op;
}

/// A catalogue that answers each query with the operations a test names for it.
struct assistant_catalogue final {
    std::vector<mcp::operation> operations{
        assistant_operation("list_currencies", "List currencies"),
        assistant_operation("save_currency", "Save a currency", true),
        assistant_operation("list_countries", "List countries")};
    std::map<std::string, std::vector<std::size_t>> answers;
    std::vector<std::string> asked;

    assistant::search search() {
        return [this](const std::string& words) {
            asked.push_back(words);
            std::vector<const mcp::operation*> out;
            if (const auto found = answers.find(words); found != answers.end())
                for (const auto i : found->second)
                    out.push_back(&operations[i]);
            return out;
        };
    }
};

}

TEST_CASE("a_question_is_searched_by_its_content_words", "[assistant]") {
    CHECK(assistant::keywords("How do I list the currencies of ORE?") ==
          std::vector<std::string>{"list", "currencies"});
    CHECK(assistant::keywords("What is a book's status") ==
          std::vector<std::string>{"book", "status"});
    CHECK(assistant::keywords("and why?").empty());
}

TEST_CASE("a_compound_question_is_searched_a_part_at_a_time", "[assistant]") {
    const auto parts =
        assistant::clauses("How do I list currencies, and what saves a currency and a country?");
    REQUIRE(parts.size() == 2);
    CHECK(parts[0] == "How do I list currencies");
    CHECK(parts[1] == "what saves a currency and a country?");
}

TEST_CASE("the_operations_a_search_finds_are_the_passages_numbered_from_one", "[assistant]") {
    assistant_catalogue catalogue;
    catalogue.answers["list currencies"] = {0, 1};

    const auto found = assistant::retrieve("How do I list currencies?", catalogue.search());

    CHECK(found.queries == std::vector<std::string>{"list currencies", "currencies", "list"});
    REQUIRE(found.passages.size() == 2);
    CHECK(found.passages[0].number == 1);
    CHECK(found.passages[0].tool == "list_currencies");
    CHECK_FALSE(found.passages[0].writes);
    CHECK(found.passages[1].tool == "save_currency");
    CHECK(found.passages[1].writes);
}

TEST_CASE("a_search_that_finds_too_little_runs_again_with_a_word_left_out", "[assistant]") {
    assistant_catalogue catalogue;
    catalogue.answers["currencies"] = {0};

    const auto found = assistant::retrieve("list every currencies", catalogue.search());

    CHECK(catalogue.asked.front() == "list every currencies");
    CHECK(catalogue.asked.size() <= 12);
    REQUIRE(found.passages.size() == 1);
    CHECK(found.passages[0].tool == "list_currencies");
}

TEST_CASE("a_question_with_no_content_words_searches_nothing", "[assistant]") {
    assistant_catalogue catalogue;
    const auto found = assistant::retrieve("and why?", catalogue.search());
    CHECK(catalogue.asked.empty());
    CHECK(found.passages.empty());
}

TEST_CASE("the_prompt_gives_the_operations_and_forbids_an_answer_without_them", "[assistant]") {
    assistant_catalogue catalogue;
    catalogue.answers["list currencies"] = {0, 1};
    const auto found = assistant::retrieve("list currencies", catalogue.search());

    const auto asked = assistant::prompt_for("list currencies", found.passages);
    CHECK_THAT(asked.system, ContainsSubstring("Answer only from the numbered operations"));
    CHECK_THAT(asked.user,
               ContainsSubstring("[1] list_currencies (reads) reference-data / currencies"));
    CHECK_THAT(asked.user, ContainsSubstring("[2] save_currency (writes)"));
    CHECK_THAT(asked.user, ContainsSubstring("Question: list currencies"));

    const auto nothing = assistant::prompt_for("how do I fly", {});
    CHECK_THAT(nothing.system, ContainsSubstring("none matched"));
    CHECK_THAT(nothing.system, ContainsSubstring("Do not answer the question from your own"));
    CHECK(nothing.user == "Question: how do I fly");
}

TEST_CASE("the_chat_body_streams_with_a_bound_on_the_answer", "[assistant]") {
    const auto body =
        boost::json::parse(assistant::chat_body({.system = "rules", .user = "Question: q"}))
            .as_object();
    CHECK(body.at("stream").as_bool());
    CHECK(body.at("max_tokens").to_number<std::uint32_t>() == assistant::answer_token_cap);
    const auto& messages = body.at("messages").as_array();
    REQUIRE(messages.size() == 2);
    CHECK(messages[0].as_object().at("role").as_string() == "system");
    CHECK(messages[1].as_object().at("content").as_string() == "Question: q");
}

TEST_CASE("a_citation_of_a_passage_that_was_not_given_is_dropped", "[assistant]") {
    const auto named = assistant::cite("Use it [1]. Or these [2, 7]. Again [1].", 2);
    CHECK(named.cited == std::vector<std::uint32_t>{1, 2});
    CHECK(named.dropped == std::vector<std::uint32_t>{7});
    CHECK(assistant::cite("No number here.", 3).cited.empty());
}

TEST_CASE("the_passages_event_names_each_operation_and_the_searches", "[assistant]") {
    assistant_catalogue catalogue;
    catalogue.answers["list currencies"] = {0};
    const auto found = assistant::retrieve("list currencies", catalogue.search());

    const auto frame = assistant::passages_event(found, 3);
    REQUIRE(frame.starts_with("event: passages\ndata: "));
    REQUIRE(frame.ends_with("\n\n"));
    const auto data = boost::json::parse(frame.substr(22, frame.size() - 24)).as_object();
    CHECK(data.at("retrievalMs").to_number<int>() == 3);
    CHECK(data.at("passages").as_array().front().as_object().at("tool").as_string() ==
          "list_currencies");
}

TEST_CASE("a_follow_up_without_content_words_searches_with_the_last_question", "[assistant]") {
    assistant_catalogue catalogue;
    catalogue.answers["list currencies"] = {0};

    const auto follow_up =
        assistant::retrieve("and why?", catalogue.search(), "How do I list currencies?");
    REQUIRE(follow_up.passages.size() == 1);
    CHECK(follow_up.passages[0].tool == "list_currencies");

    catalogue.asked.clear();
    catalogue.answers["countries"] = {2};
    const auto own = assistant::retrieve(
        "What about the countries?", catalogue.search(), "How do I list currencies?");
    REQUIRE(own.passages.size() == 1);
    CHECK(own.passages[0].tool == "list_countries");
    CHECK_FALSE(std::ranges::contains(catalogue.asked, std::string("list currencies")));
}

TEST_CASE("a_stored_answers_citations_do_not_count_in_a_later_exchange", "[assistant]") {
    CHECK(assistant::neutralise_citations("Use it [1]. Or these [2, 7]. A list [a] stays.") ==
          "Use it [cited earlier]. Or these [cited earlier]. A list [a] stays.");
}

TEST_CASE("the_history_is_the_newest_whole_exchanges_that_fit", "[assistant]") {
    const std::vector<assistant::prior_exchange> turns{{"first?", "one [1]"},
                                                       {"unanswered?", ""},
                                                       {"second?", std::string(40, 'b')},
                                                       {"third?", std::string(40, 'c')}};

    const auto all = assistant::history_window(turns);
    REQUIRE(all.size() == 3);
    CHECK(all[0] == assistant::prior_exchange{"first?", "one [cited earlier]"});
    CHECK(all[2].question == "third?");
    CHECK(assistant::history_bytes(all) == 6 + 19 + 7 + 40 + 6 + 40);

    const auto two = assistant::history_window(turns, 2);
    REQUIRE(two.size() == 2);
    CHECK(two[0].question == "second?");

    // The third exchange takes 46 bytes and the second 47, so 92 bytes hold one whole exchange.
    const auto tight = assistant::history_window(turns, 8, 92);
    REQUIRE(tight.size() == 1);
    CHECK(tight[0].question == "third?");
    CHECK(assistant::history_window(turns, 8, 93).size() == 2);
    CHECK(assistant::history_window(turns, 8, 45).empty());
    CHECK(assistant::history_window(turns, 8, 0).empty());
}

TEST_CASE("the_history_takes_what_the_question_and_the_answer_leave_of_the_context",
          "[assistant]") {
    const auto cap = assistant::answer_token_cap;
    CHECK(assistant::history_budget(cap, 0) == 0);
    CHECK(assistant::history_budget(cap + 1000, 4000 - 1024) == 0);
    CHECK(assistant::history_budget(cap + 1000, 2000, 1000) == 1000);
    CHECK(assistant::history_budget(65536, 5000) == assistant::history_byte_ceiling);
}

TEST_CASE("the_prompt_gives_the_earlier_exchanges_between_the_rules_and_the_question",
          "[assistant]") {
    assistant_catalogue catalogue;
    catalogue.answers["list currencies"] = {0};
    const auto found = assistant::retrieve("list currencies", catalogue.search());
    const std::vector<assistant::prior_exchange> history{{"What is first?", "This [2]."}};

    const auto asked = assistant::prompt_for("list currencies", found.passages, history);
    REQUIRE(asked.history.size() == 2);
    CHECK(asked.history[0].role == "user");
    CHECK(asked.history[0].content == "What is first?");
    CHECK(asked.history[1].role == "assistant");
    CHECK(asked.history[1].content == "This [cited earlier].");

    const auto messages =
        boost::json::parse(assistant::chat_body(asked)).as_object().at("messages").as_array();
    REQUIRE(messages.size() == 4);
    CHECK(messages[0].as_object().at("role").as_string() == "system");
    CHECK(messages[1].as_object().at("content").as_string() == "What is first?");
    CHECK(messages[2].as_object().at("role").as_string() == "assistant");
    CHECK_THAT(std::string(messages[3].as_object().at("content").as_string()),
               ContainsSubstring("Question: list currencies"));

    const auto nothing = assistant::prompt_for("and then?", {}, history);
    CHECK_THAT(nothing.system, ContainsSubstring("If the conversation above already answers"));
    CHECK_THAT(assistant::prompt_for("and then?", {}).system,
               !ContainsSubstring("conversation above"));
}

TEST_CASE("a_conversation_is_named_by_its_first_question_cut_at_a_word", "[assistant]") {
    CHECK(assistant::title_of("  How do I list currencies?\nAnd more.") ==
          "How do I list currencies?");
    const auto title = assistant::title_of(std::string(30, 'a') + " " + std::string(70, 'b'));
    CHECK(title == std::string(30, 'a') + " …");
    CHECK(assistant::title_of(" \n ").empty());
}
