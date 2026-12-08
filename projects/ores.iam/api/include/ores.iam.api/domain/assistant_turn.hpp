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
/**
 * AUTO-GENERATED FILE - DO NOT EDIT MANUALLY
 * Template: cpp_domain_type_class.hpp.mustache
 * To modify, update the template and regenerate.
 */
#ifndef ORES_IAM_API_DOMAIN_ASSISTANT_TURN_HPP
#define ORES_IAM_API_DOMAIN_ASSISTANT_TURN_HPP

#include <chrono>
#include <string>
#include <string_view>

namespace ores::iam::domain {

/**
 * @brief One exchange of a conversation with the assistant: the question, what the model was given,
 * and the answer as it settled.
 *
 * A row is one exchange of a [[id:09EF8736-B2BA-4E07-9EEF-DD3F4DD44580][conversation]]: the
 * question, the operations the model was given, the answer and the reasoning as they stand, and how
 * the exchange ended. It is inserted as streaming when the question is asked and settled once, as
 * done, failed or stopped. A row left streaming by a process that stopped stays streaming in the
 * table: one gateway cannot tell another's live stream from a dead one, so no process settles
 * another's row. A read states such a row as cut once it has gone fifteen minutes without a change.
 * A live stream cannot be silent that long, because it fails after ten minutes without a line from
 * the model.
 *
 * retrieval, done and failure hold the events the live stream sent, as
 * JSON text, so a restored conversation cannot differ from the one that streamed.
 *
 * Its tenant_id is an ordinary text column isolated by a policy in
 * iam_rls_policies_create.sql.
 *
 * The table is internal, so only the data layer and the SQL schema are generated.
 * The reads and the changes stay hand-written in assistant_conversation_store.
 */
struct assistant_turn final {
    /**
     * @brief The tenant the conversation belongs to.
     *
     * It begins the key, so a row's tenant is part of what identifies it.
     */
    std::string tenant_id;

    /**
     * @brief The exchange's id, a uuid in its text form.
     */
    std::string id;

    /**
     * @brief The conversation the exchange belongs to.
     */
    std::string conversation_id;

    /**
     * @brief The place of the exchange in its conversation, from 1.
     */
    int ord = 0;

    /**
     * @brief The question as it was asked.
     */
    std::string question;

    /**
     * @brief When the question was asked.
     */
    std::chrono::system_clock::time_point asked_at;

    /**
     * @brief The passages event the stream sent, as JSON.
     */
    std::string retrieval;

    /**
     * @brief The answer as it stands: a snapshot while it streams, the whole answer once settled.
     */
    std::string answer;

    /**
     * @brief The model's reasoning as it stands.
     */
    std::string thought;

    /**
     * @brief One of streaming, done, failed, stopped and cut.
     */
    std::string status;

    /**
     * @brief The done event the stream sent, as JSON; empty until the exchange is done.
     */
    std::string done;

    /**
     * @brief The failure event the stream sent, as JSON; empty unless the exchange failed.
     */
    std::string failure;

    /**
     * @brief The model that answered.
     */
    std::string model;

    /**
     * @brief When the row last changed.
     */
    std::chrono::system_clock::time_point updated_at;

    /**
     * @brief Value equality.
     *
     * Every generated domain type is a value: two of them are equal when their
     * members are, whatever the entity means. A test that round-trips one
     * through the wire asserts exactly that, so equality is part of the shape
     * rather than something each entity decides -- an entity without it cannot
     * be round-trip tested at all, which is why the omission went unnoticed
     * until the diff payloads were the first generated types to have a test.
     */
    friend bool operator==(const assistant_turn&, const assistant_turn&) = default;
};

/**
 * @brief Dispatch-key identifier for assistant_turn, e.g. for the
 * generic history-diff request and action registries. Single source
 * of truth: every call site spells entity_type_of(value) regardless
 * of which entity it holds.
 */
[[nodiscard]] constexpr std::string_view entity_type_of(const assistant_turn&) {
    return "ores.iam.assistant_turn";
}

}

#endif
