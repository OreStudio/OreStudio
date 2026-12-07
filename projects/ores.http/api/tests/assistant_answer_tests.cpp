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
