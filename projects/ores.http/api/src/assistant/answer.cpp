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
#include <array>
#include <cctype>
#include <charconv>
#include <regex>
#include <utility>

namespace ores::http::assistant {

namespace {

constexpr std::size_t max_passages = 8;
constexpr std::size_t passage_bytes = 400;
constexpr std::size_t enough_hits = 3;
constexpr std::size_t max_queries = 12;
constexpr std::size_t max_clauses = 3;

constexpr std::array<std::string_view, 62> stop_words{
    "a",     "about", "an",     "and",  "are",   "as",    "at",        "be",        "by",
    "can",   "could", "do",     "does", "for",   "from",  "has",       "have",      "how",
    "i",     "in",    "is",     "it",   "its",   "me",    "my",        "of",        "on",
    "or",    "our",   "should", "so",   "that",  "the",   "their",     "them",      "then",
    "there", "these", "they",   "this", "to",    "use",   "used",      "uses",      "using",
    "was",   "we",    "what",   "when", "where", "which", "who",       "why",       "will",
    "with",  "would", "you",    "your", "ore",   "ores",  "operation", "operations"};

constexpr std::string_view catalogue_rules =
    "You answer questions about what a person can do in ORE Studio, a system for trading and "
    "risk. Answer only from the numbered operations, which are the operations this person may "
    "call. After each sentence that uses an operation, cite it with its number in square "
    "brackets, like [2]. Name an operation by its name as it is written. Say whether an "
    "operation reads or writes when that matters to the question. You cannot call an "
    "operation, and you hold none of ORE's data: do not state a record, a value or a count.\n\n"
    "If the operations do not answer the question, say so. Answer in at most five sentences.";

constexpr std::string_view no_match_rules =
    "You answer questions about what a person can do in ORE Studio. ORE searched the operations "
    "this person may call for the user's question and none matched. Tell the user, in one or two "
    "sentences, that no operation matched their question, and suggest asking with other words. "
    "Do not answer the question from your own knowledge and cite nothing.";

std::string lower(std::string_view text) {
    std::string out(text);
    std::ranges::transform(out, out.begin(), [](unsigned char c) { return std::tolower(c); });
    return out;
}

std::string cut(std::string_view text, std::size_t bytes) {
    if (text.size() <= bytes)
        return std::string(text);
    auto end = text.substr(0, bytes).rfind(' ');
    if (end == std::string_view::npos || end == 0) {
        end = bytes;
        // A UTF-8 continuation byte starts no character, so the cut moves back off it.
        while (end > 0 && (static_cast<unsigned char>(text[end]) & 0xC0) == 0x80)
            --end;
    }
    return std::string(text.substr(0, end)) + " …";
}

std::string joined(std::span<const std::string> words) {
    std::string out;
    for (const auto& w : words)
        out += (out.empty() ? "" : " ") + w;
    return out;
}

std::vector<const mcp::operation*> search_relaxed(std::string_view clause,
                                                  const search& find,
                                                  std::size_t budget,
                                                  std::vector<std::string>& queries) {
    const auto terms = keywords(clause);
    std::vector<const mcp::operation*> found;
    const auto run = [&](std::string q) {
        if (q.empty() || budget == 0)
            return;
        --budget;
        queries.push_back(q);
        for (const auto* op : find(q))
            if (!std::ranges::contains(found, op))
                found.push_back(op);
    };
    run(joined(terms));
    for (std::size_t drop = 1; found.size() < enough_hits && budget > 0 && drop < terms.size();
         ++drop)
        for (std::size_t i = 0; budget > 0 && i + drop <= terms.size(); ++i) {
            std::vector<std::string> kept(terms.begin(), terms.begin() + static_cast<long>(i));
            kept.insert(kept.end(), terms.begin() + static_cast<long>(i + drop), terms.end());
            run(joined(kept));
        }
    return found;
}

std::string text_of(const mcp::operation& op) {
    auto text = op.summary;
    if (!op.description.empty() && op.description != op.summary)
        text += (text.empty() ? "" : ". ") + op.description;
    return cut(text, passage_bytes);
}

}

std::vector<std::string> keywords(std::string_view question) {
    static const std::regex word(R"([A-Za-z0-9][A-Za-z0-9.+_'-]*[A-Za-z0-9+]|[A-Za-z0-9])");
    std::vector<std::string> out;
    const std::string text(question);
    for (auto it = std::sregex_iterator(text.begin(), text.end(), word);
         it != std::sregex_iterator();
         ++it) {
        auto w = lower(it->str());
        if (w.ends_with("'s"))
            w.resize(w.size() - 2);
        if (!w.empty() && !std::ranges::contains(stop_words, w) && !std::ranges::contains(out, w))
            out.push_back(std::move(w));
    }
    return out;
}

std::vector<std::string> clauses(std::string_view question) {
    static const std::regex join(
        R"(,?\s+and\s+(?=(?:what|which|how|where|why|who|when|does|do|is|are)\b))",
        std::regex::icase);
    std::vector<std::string> out;
    const std::string text(question);
    for (auto it = std::sregex_token_iterator(text.begin(), text.end(), join, -1);
         it != std::sregex_token_iterator();
         ++it) {
        if (it->str().find_first_not_of(" \t\n") == std::string::npos)
            continue;
        if (out.size() + 1 == max_clauses) {
            out.emplace_back(it->first, text.end());
            break;
        }
        out.push_back(it->str());
    }
    return out;
}

retrieval retrieve(std::string_view question, const search& find) {
    retrieval out;
    std::vector<std::vector<const mcp::operation*>> ranked;
    const auto parts = clauses(question);
    for (const auto& clause : parts)
        ranked.push_back(search_relaxed(clause, find, max_queries / parts.size(), out.queries));
    for (std::size_t i = 0; out.passages.size() < max_passages; ++i) {
        bool any = false;
        for (const auto& group : ranked) {
            if (i >= group.size())
                continue;
            any = true;
            const auto& op = *group[i];
            if (out.passages.size() == max_passages ||
                std::ranges::contains(out.passages, op.tool, &passage::tool))
                continue;
            out.passages.push_back({.number = static_cast<std::uint32_t>(out.passages.size() + 1),
                                    .tool = op.tool,
                                    .area = op.area,
                                    .entity = op.entity,
                                    .summary = op.summary,
                                    .writes = op.writes,
                                    .text = text_of(op)});
        }
        if (!any)
            break;
    }
    return out;
}

prompt prompt_for(std::string_view question, std::span<const passage> passages) {
    prompt out;
    if (passages.empty()) {
        out.system = no_match_rules;
        out.user = "Question: " + std::string(question);
        return out;
    }
    out.system = catalogue_rules;
    std::string user = "Operations:\n\n";
    for (const auto& p : passages)
        user += "[" + std::to_string(p.number) + "] " + p.tool +
                (p.writes ? " (writes) " : " (reads) ") + p.area + " / " + p.entity + "\n" +
                p.text + "\n\n";
    user += "Question: " + std::string(question);
    out.user = std::move(user);
    return out;
}

std::string chat_body(const prompt& asked) {
    boost::json::array messages;
    messages.push_back(boost::json::object{{"role", "system"}, {"content", asked.system}});
    messages.push_back(boost::json::object{{"role", "user"}, {"content", asked.user}});
    boost::json::object root;
    root["messages"] = std::move(messages);
    root["stream"] = true;
    root["stream_options"] = boost::json::object{{"include_usage", true}};
    root["temperature"] = 0.1;
    root["top_k"] = 50;
    root["repeat_penalty"] = 1.1;
    root["seed"] = 42;
    root["max_tokens"] = answer_token_cap;
    root["chat_template_kwargs"] = boost::json::object{{"enable_thinking", true}};
    return boost::json::serialize(root);
}

citations cite(std::string_view answer, std::size_t passages) {
    static const std::regex group(R"(\[(\d+(?:\s*,\s*\d+)*)\])");
    static const std::regex number(R"(\d+)");
    citations out;
    const std::string text(answer);
    for (auto g = std::sregex_iterator(text.begin(), text.end(), group);
         g != std::sregex_iterator();
         ++g) {
        const auto inner = (*g)[1].str();
        for (auto n = std::sregex_iterator(inner.begin(), inner.end(), number);
             n != std::sregex_iterator();
             ++n) {
            std::uint32_t value = 0;
            const auto digits = n->str();
            const auto [end, ec] =
                std::from_chars(digits.data(), digits.data() + digits.size(), value);
            if (ec != std::errc{})
                value = UINT32_MAX;
            auto& into = value >= 1 && value <= passages ? out.cited : out.dropped;
            if (!std::ranges::contains(out.cited, value) &&
                !std::ranges::contains(out.dropped, value))
                into.push_back(value);
        }
    }
    return out;
}

std::string event(std::string_view name, std::string_view data) {
    return "event: " + std::string(name) + "\ndata: " + std::string(data) + "\n\n";
}

std::string passages_event(const retrieval& found, std::uint32_t retrieval_ms) {
    boost::json::array given;
    for (const auto& p : found.passages)
        given.push_back(boost::json::object{{"number", p.number},
                                            {"tool", p.tool},
                                            {"area", p.area},
                                            {"entity", p.entity},
                                            {"summary", p.summary},
                                            {"writes", p.writes}});
    boost::json::object root;
    root["queries"] = boost::json::value_from(found.queries);
    root["retrievalMs"] = retrieval_ms;
    root["passages"] = std::move(given);
    return event("passages", boost::json::serialize(root));
}

}
