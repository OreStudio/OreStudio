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
 */
[[nodiscard]] ORES_HTTP_API_EXPORT retrieval retrieve(std::string_view question,
                                                      const search& find);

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
 * tell the user that no operation matched; and the user's message, the
 * numbered operations and then the question.
 */
struct prompt final {
    std::string system;
    std::string user;
};

[[nodiscard]] ORES_HTTP_API_EXPORT prompt prompt_for(std::string_view question,
                                                     std::span<const passage> passages);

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

}

#endif
