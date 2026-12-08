/* -*- mode: c++; tab-width: 4; indent-tabs-mode: nil; c-basic-offset: 4 -*-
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
#include "ores.iam.core/repository/assistant_conversation_store.hpp"
#include "ores.database/query_builder/execute.hpp"
#include "ores.iam.core/repository/assistant_conversation_repository.hpp"
#include "ores.iam.core/repository/assistant_turn_repository.hpp"
#include "ores.iam.core/repository/audit_scope.hpp"
#include <boost/lexical_cast.hpp>
#include <boost/uuid/random_generator.hpp>
#include <boost/uuid/uuid_io.hpp>
#include <algorithm>
#include <chrono>

namespace ores::iam::repository {

namespace {

using ores::database::query_builder::execute_parameterized_string_query;
using ores::database::query_builder::execute_parameterized_multi_column_query;

constexpr std::string_view iso =
    R"(to_char(% at time zone 'UTC', 'YYYY-MM-DD"T"HH24:MI:SS.MS"Z"'))";

std::string iso_of(std::string_view column) {
    std::string out(iso);
    out.replace(out.find('%'), 1, column);
    return out;
}

std::string new_id() {
    return boost::lexical_cast<std::string>(boost::uuids::random_generator()());
}

/// The first three parameters of every statement that names its owner.
std::vector<std::optional<std::string>> owned(const assistant_owner& who,
                                              std::initializer_list<std::string> more) {
    std::vector<std::optional<std::string>> out{who.tenant_id, who.account_id, who.party_id};
    out.insert(out.end(), more.begin(), more.end());
    return out;
}

constexpr std::string_view owner_filter = "tenant_id = $1 and account_id = $2 and party_id = $3";

/// The conversation, when it is the owner's; another owner's is as an absent one.
std::optional<domain::assistant_conversation>
owned_conversation(const audit_scope& scope, const assistant_owner& who, const std::string& id) {
    auto found = assistant_conversation_repository().read_latest(scope.ctx, scope.tenant_id, id);
    if (found.empty() || found.front().account_id != who.account_id ||
        found.front().party_id != who.party_id)
        return std::nullopt;
    return std::move(found.front());
}

/// The exchange, while it still streams; a settled or deleted one takes no more.
std::optional<domain::assistant_turn> streaming_turn(const audit_scope& scope,
                                                     const std::string& id) {
    auto found = assistant_turn_repository().read_latest(scope.ctx, scope.tenant_id, id);
    if (found.empty() || found.front().status != assistant_conversations::streaming)
        return std::nullopt;
    return std::move(found.front());
}

}

assistant_conversation_store::assistant_conversation_store(const context& ctx)
    : ctx_(ctx) {}

std::string assistant_conversation_store::create(const assistant_owner& who) const {
    const auto scope = audit_scope_for(ctx_, who.tenant_id);
    domain::assistant_conversation made;
    made.tenant_id = scope.tenant_id;
    made.id = new_id();
    made.account_id = who.account_id;
    made.party_id = who.party_id;
    made.created_at = std::chrono::system_clock::now();
    made.updated_at = made.created_at;
    assistant_conversation_repository().write(scope.ctx, made);
    return made.id;
}

std::vector<assistant_conversation_summary>
assistant_conversation_store::list(const assistant_owner& who) const {
    const auto scope = audit_scope_for(ctx_, who.tenant_id);
    const auto rows = execute_parameterized_multi_column_query(
        scope.ctx,
        "select id, title, " + iso_of("created_at") + ", " + iso_of("updated_at") +
            " from ores_iam_assistant_conversations_tbl where " + std::string(owner_filter) +
            " order by updated_at desc limit " + std::to_string(list_limit),
        owned({scope.tenant_id, who.account_id, who.party_id}, {}),
        lg(),
        "Listing a person's conversations with the assistant");
    std::vector<assistant_conversation_summary> out;
    out.reserve(rows.size());
    for (const auto& row : rows) {
        if (row.size() != 4)
            continue;
        out.push_back(
            {row[0].value_or(""), row[1].value_or(""), row[2].value_or(""), row[3].value_or("")});
    }
    return out;
}

std::optional<assistant_conversation_page>
assistant_conversation_store::find(const assistant_owner& who,
                                   const std::string& conversation) const {
    const auto scope = audit_scope_for(ctx_, who.tenant_id);
    const assistant_owner in{scope.tenant_id, who.account_id, who.party_id};
    const auto head = execute_parameterized_multi_column_query(
        scope.ctx,
        "select id, title, " + iso_of("created_at") + ", " + iso_of("updated_at") +
            " from ores_iam_assistant_conversations_tbl where " + std::string(owner_filter) +
            " and id = $4",
        owned(in, {conversation}),
        lg(),
        "Reading a conversation with the assistant");
    if (head.empty() || head.front().size() != 4)
        return std::nullopt;
    assistant_conversation_page out;
    const auto& h = head.front();
    out.summary = {h[0].value_or(""), h[1].value_or(""), h[2].value_or(""), h[3].value_or("")};
    const auto rows = execute_parameterized_multi_column_query(
        scope.ctx,
        "select id, ord::text, question, " + iso_of("asked_at") +
            ", retrieval, answer, thought, "
            "case when status = 'streaming' and updated_at < now() - interval '" +
            std::string(stale_after) +
            "' then 'cut' else status end, done, failure, model "
            "from ores_iam_assistant_turns_tbl where tenant_id = $1 and conversation_id = $2 "
            "order by ord",
        {scope.tenant_id, conversation},
        lg(),
        "Reading the exchanges of a conversation with the assistant");
    out.turns.reserve(rows.size());
    for (const auto& row : rows) {
        if (row.size() != 11)
            continue;
        const auto text = [&](std::size_t i) {
            return row[i].value_or("");
        };
        out.turns.push_back({.id = text(0),
                             .ord = std::stoi(row[1].value_or("0")),
                             .question = text(2),
                             .asked_at = text(3),
                             .retrieval = text(4),
                             .answer = text(5),
                             .thought = text(6),
                             .status = text(7),
                             .done = text(8),
                             .failure = text(9),
                             .model = text(10)});
    }
    return out;
}

bool assistant_conversation_store::remove(const assistant_owner& who,
                                          const std::string& conversation) const {
    const auto scope = audit_scope_for(ctx_, who.tenant_id);
    if (!owned_conversation(scope, who, conversation))
        return false;
    const auto turns = execute_parameterized_string_query(
        scope.ctx,
        "select id from ores_iam_assistant_turns_tbl where tenant_id = $1 and "
        "conversation_id = $2",
        {scope.tenant_id, conversation},
        lg(),
        "Reading the exchanges of a conversation to delete");
    // The exchanges go first, so a delete that stops half-way leaves a
    // conversation that can be deleted again and no exchange without one.
    for (const auto& turn : turns)
        assistant_turn_repository().remove(scope.ctx, scope.tenant_id, turn);
    assistant_conversation_repository().remove(scope.ctx, scope.tenant_id, conversation);
    return true;
}

std::optional<assistant_conversation_state> assistant_conversation_store::state(
    const assistant_owner& who, const std::string& conversation, std::size_t most_answered) const {
    const auto scope = audit_scope_for(ctx_, who.tenant_id);
    const auto head = execute_parameterized_multi_column_query(
        scope.ctx,
        "select (select count(*) from ores_iam_assistant_turns_tbl t where t.tenant_id = $1 and "
        "t.conversation_id = c.id and t.status = 'done' and t.answer <> '')::text, "
        "coalesce((select question from ores_iam_assistant_turns_tbl t where t.tenant_id = $1 "
        "and t.conversation_id = c.id order by ord desc limit 1), '') "
        "from ores_iam_assistant_conversations_tbl c where " +
            std::string(owner_filter) + " and id = $4",
        owned({scope.tenant_id, who.account_id, who.party_id}, {conversation}),
        lg(),
        "Reading the state of a conversation with the assistant");
    if (head.empty() || head.front().size() != 2)
        return std::nullopt;
    assistant_conversation_state out;
    out.answered_in_all = static_cast<std::uint32_t>(std::stoul(head.front()[0].value_or("0")));
    out.last_question = head.front()[1].value_or("");
    const auto rows = execute_parameterized_multi_column_query(
        scope.ctx,
        "select question, answer from ores_iam_assistant_turns_tbl where tenant_id = $1 and "
        "conversation_id = $2 and status = 'done' and answer <> '' order by ord desc limit $3::int",
        {scope.tenant_id, conversation, std::to_string(most_answered)},
        lg(),
        "Reading the answered exchanges of a conversation with the assistant");
    for (const auto& row : rows)
        if (row.size() == 2)
            out.answered.push_back({row[0].value_or(""), row[1].value_or("")});
    std::ranges::reverse(out.answered);
    return out;
}

std::optional<assistant_begun_turn>
assistant_conversation_store::begin_turn(const assistant_owner& who,
                                         const std::string& conversation,
                                         const std::string& question,
                                         const std::string& title,
                                         const std::string& retrieval,
                                         const std::string& model) const {
    const auto scope = audit_scope_for(ctx_, who.tenant_id);
    auto kept = owned_conversation(scope, who, conversation);
    if (!kept)
        return std::nullopt;
    const auto last = execute_parameterized_string_query(
        scope.ctx,
        "select coalesce(max(ord), 0)::text from ores_iam_assistant_turns_tbl where "
        "tenant_id = $1 and conversation_id = $2",
        {scope.tenant_id, conversation},
        lg(),
        "Reading the last place of a conversation with the assistant");
    const auto now = std::chrono::system_clock::now();

    // Two questions asked at once in one conversation may take the same place;
    // the unique index on the place refuses the second, which then fails.
    domain::assistant_turn turn;
    turn.tenant_id = scope.tenant_id;
    turn.id = new_id();
    turn.conversation_id = conversation;
    turn.ord = (last.empty() ? 0 : std::stoi(last.front())) + 1;
    turn.question = question;
    turn.asked_at = now;
    turn.retrieval = retrieval;
    turn.status = std::string(streaming);
    turn.model = model;
    turn.updated_at = now;
    assistant_turn_repository().write(scope.ctx, turn);

    if (kept->title.empty())
        kept->title = title;
    kept->updated_at = now;
    assistant_conversation_repository().write(scope.ctx, *kept);
    return assistant_begun_turn{turn.id, turn.ord};
}

void assistant_conversation_store::save_partial(const std::string& tenant_id,
                                                const std::string& turn,
                                                const std::string& answer,
                                                const std::string& thought) const {
    const auto scope = audit_scope_for(ctx_, tenant_id);
    auto kept = streaming_turn(scope, turn);
    if (!kept)
        return;
    kept->answer = answer;
    kept->thought = thought;
    kept->updated_at = std::chrono::system_clock::now();
    assistant_turn_repository().write(scope.ctx, *kept);
}

void assistant_conversation_store::finish(const std::string& tenant_id,
                                          const std::string& turn,
                                          std::string_view status,
                                          const std::string& answer,
                                          const std::string& thought,
                                          const std::string& done_event,
                                          const std::string& failure_event) const {
    const auto scope = audit_scope_for(ctx_, tenant_id);
    auto kept = streaming_turn(scope, turn);
    if (!kept)
        return;
    kept->status = std::string(status);
    kept->answer = answer;
    kept->thought = thought;
    kept->done = done_event;
    kept->failure = failure_event;
    kept->updated_at = std::chrono::system_clock::now();
    assistant_turn_repository().write(scope.ctx, *kept);
}

}
