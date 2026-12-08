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
#ifndef ORES_HTTP_API_ASSISTANT_ANSWER_HPP
#define ORES_HTTP_API_ASSISTANT_ANSWER_HPP

#include "ores.http.api/export.hpp"
#include "ores.http.api/mcp/operation_catalogue.hpp"
#include <cstddef>
#include <cstdint>
#include <functional>
#include <span>
#include <string>
#include <string_view>
#include <vector>

namespace ores::http::assistant {

/**
 * @brief An operation handed to the model: how the stream names it, and its
 * text as the prompt gives it.
 */
struct passage final {
    std::uint32_t number = 0;
    std::string tool;
    std::string area;
    std::string entity;
    std::string summary;
    bool writes = false;
    std::string text;
};

/**
 * @brief What the assistant found for a question: the searches it ran, in
 * order, and the operations it hands the model, numbered from 1.
 */
struct retrieval final {
    std::vector<std::string> queries;
    std::vector<passage> passages;
};

/// Runs one search of the catalogue the caller may call, best match first.
using search = std::function<std::vector<const mcp::operation*>(const std::string& words)>;

/**
 * @brief The words of @p question worth searching for, lower case, in order
 * and once each: the question less its function words, a trailing 's, and the
 * names every operation matches.
 */
[[nodiscard]] ORES_HTTP_API_EXPORT std::vector<std::string> keywords(std::string_view question);

/**
 * @brief The parts of a compound question, "How do I X, and what is Y?", each
 * searched on its own; the question itself when it has one part. At most
 * three: the third holds whatever follows the second.
 */
[[nodiscard]] ORES_HTTP_API_EXPORT std::vector<std::string> clauses(std::string_view question);

/**
 * @brief The operations for @p question: each clause's keywords searched
 * together, and while fewer than three operations match, again with each run
 * of one keyword left out, then of two, down to one keyword alone; the clauses' matches interleaved
 * best first; one passage for an operation, at most eight. A question costs at most twelve searches
 * however long it is, shared evenly between its clauses.
 *
 * A follow-up such as "and why?" has no keywords of its own; its search then
 * uses @p previous_question, the last question asked in the conversation, so
 * it continues the topic and does not search for nothing. A question that has
 * keywords searches with them alone.
 */
[[nodiscard]] ORES_HTTP_API_EXPORT retrieval retrieve(std::string_view question,
                                                      const search& find,
                                                      std::string_view previous_question = {});

/**
 * @brief One exchange of a conversation, as the model's history gives it: the
 * question as it was asked and the answer as it settled.
 */
struct prior_exchange final {
    std::string question;
    std::string answer;
    friend bool operator==(const prior_exchange&, const prior_exchange&) = default;
};

/**
 * @brief What one answer's prompt held of the conversation, for the panel's
 * context line: the bytes the history may take, the earlier exchanges it
 * held and their bytes, and the answered exchanges it left out.
 */
struct history_usage final {
    std::uint32_t budget = 0;
    std::uint32_t turns = 0;
    std::uint32_t bytes = 0;
    std::uint32_t dropped = 0;
    friend bool operator==(const history_usage&, const history_usage&) = default;
};

/**
 * @brief @p answer with every citation group replaced by "[cited earlier]":
 * a stored answer's numbers name the operations of its own exchange, which the
 * current one does not give, so they must not count as citations of it.
 */
[[nodiscard]] ORES_HTTP_API_EXPORT std::string neutralise_citations(std::string_view answer);

/// The most earlier exchanges one prompt holds.
inline constexpr std::size_t history_turn_limit = 8;

/// The most bytes of earlier exchanges one prompt holds, whatever the context.
inline constexpr std::size_t history_byte_ceiling = 24000;

/**
 * @brief The newest exchanges, oldest first, that fit the model's history: at
 * most @p max_turns, and at most @p max_bytes of question and neutralised
 * answer. An exchange that does not fit drops it and every older one; an
 * exchange without an answer is left out, since it gives the model nothing.
 * The window keeps whole exchanges, never half of one.
 */
[[nodiscard]] ORES_HTTP_API_EXPORT std::vector<prior_exchange>
history_window(std::span<const prior_exchange> turns,
               std::size_t max_turns = history_turn_limit,
               std::size_t max_bytes = history_byte_ceiling);

/// The bytes @p exchanges take as history, which is what the window counted.
[[nodiscard]] ORES_HTTP_API_EXPORT std::uint32_t
history_bytes(std::span<const prior_exchange> exchanges);

/// One message of the chat the model answers.
struct message final {
    std::string role;
    std::string content;
    friend bool operator==(const message&, const message&) = default;
};

/**
 * @brief The most tokens one answer may generate, reasoning included. The
 * prompt asks for at most five sentences, so the cap leaves room for a
 * thinking model's reasoning before it writes them.
 */
inline constexpr std::uint32_t answer_token_cap = 4096;

/// The most bytes of a question the assistant reads.
inline constexpr std::size_t question_limit = 2000;

/**
 * @brief The chat the model answers: the system prompt, which tells the model
 * to answer from the numbered operations alone or, when there are none, to
 * tell the user that no operation matched; the conversation's earlier
 * exchanges, oldest first; and the user's message, the numbered operations
 * and then the question.
 *
 * The messages only grow across a conversation, so llama-server's prompt cache
 * may reuse the shared start. A stored question is bare, without its
 * operations, so the reuse stops at the exchange before the current one.
 */
struct prompt final {
    std::string system;
    std::vector<message> history;
    std::string user;
};

[[nodiscard]] ORES_HTTP_API_EXPORT prompt prompt_for(std::string_view question,
                                                     std::span<const passage> passages,
                                                     std::span<const prior_exchange> history = {});

/**
 * @brief The bytes of history a context of @p context_tokens leaves after
 * @p prompt_bytes of system and current user message, the answer's token cap
 * and @p slack of headroom, at four bytes a token; at most
 * @ref history_byte_ceiling.
 */
[[nodiscard]] ORES_HTTP_API_EXPORT std::size_t
history_budget(std::uint32_t context_tokens, std::size_t prompt_bytes, std::size_t slack = 1024);

/**
 * @brief The body of llama-server's /v1/chat/completions request for
 * @p asked: streamed, with thinking on and at most @ref answer_token_cap
 * tokens.
 */
[[nodiscard]] ORES_HTTP_API_EXPORT std::string chat_body(const prompt& asked);

/**
 * @brief The passage numbers @p answer names as [n] or [n, m], once each in
 * the order first named: cited when 1 to @p passages, dropped otherwise.
 */
struct citations final {
    std::vector<std::uint32_t> cited;
    std::vector<std::uint32_t> dropped;
};

[[nodiscard]] ORES_HTTP_API_EXPORT citations cite(std::string_view answer, std::size_t passages);

/// One server-sent event: its name and its data, one line of JSON.
[[nodiscard]] ORES_HTTP_API_EXPORT std::string event(std::string_view name, std::string_view data);

/// The =passages= event: the searches that ran and the operations they gave.
[[nodiscard]] ORES_HTTP_API_EXPORT std::string passages_event(const retrieval& found,
                                                              std::uint32_t retrieval_ms);

/// The data of the =passages= event, which a conversation stores with its exchange.
[[nodiscard]] ORES_HTTP_API_EXPORT std::string passages_json(const retrieval& found,
                                                             std::uint32_t retrieval_ms);

/// The name a conversation takes from its first question: the question, cut at a word.
[[nodiscard]] ORES_HTTP_API_EXPORT std::string title_of(std::string_view question);

}

#endif
