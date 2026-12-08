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
#ifndef ORES_IAM_API_DOMAIN_ASSISTANT_CONVERSATION_HPP
#define ORES_IAM_API_DOMAIN_ASSISTANT_CONVERSATION_HPP

#include <chrono>
#include <string>
#include <string_view>

namespace ores::iam::domain {

/**
 * @brief One conversation a person holds with the assistant of ORE Studio, acting for one party.
 *
 * A row is one conversation of a person with the assistant. It belongs to the
 * tenant, the account and the party that the person acted for when it began, and
 * nobody else reads or deletes it: every statement of the store filters by the
 * three. Its exchanges are rows of
 * [[id:D6C51E92-7AC7-4FA3-A896-9E58754CD874][ores.iam.assistant_turn]].
 *
 * Its tenant_id is an ordinary text column isolated by a policy in
 * iam_rls_policies_create.sql, as the agent call log is. Only ores.http writes
 * it, through a session of the conversation's own tenant.
 *
 * The table is internal, so only the data layer and the SQL schema are generated.
 * The reads and the changes stay hand-written in assistant_conversation_store.
 */
struct assistant_conversation final {
    /**
     * @brief The tenant the conversation belongs to.
     *
     * It begins the key, so a row's tenant is part of what identifies it.
     */
    std::string tenant_id;

    /**
     * @brief The conversation's id, a uuid in its text form.
     */
    std::string id;

    /**
     * @brief The party the person acted for. An answer names the operations that party may call.
     */
    std::string party_id;

    /**
     * @brief The person the conversation belongs to.
     */
    std::string account_id;

    /**
     * @brief The first question, cut short, which names the conversation in a list.
     */
    std::string title;

    /**
     * @brief When the conversation began.
     */
    std::chrono::system_clock::time_point created_at;

    /**
     * @brief When its last exchange was asked. The list is ordered by it.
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
    friend bool operator==(const assistant_conversation&, const assistant_conversation&) = default;
};

/**
 * @brief Dispatch-key identifier for assistant_conversation, e.g. for the
 * generic history-diff request and action registries. Single source
 * of truth: every call site spells entity_type_of(value) regardless
 * of which entity it holds.
 */
[[nodiscard]] constexpr std::string_view entity_type_of(const assistant_conversation&) {
    return "ores.iam.assistant_conversation";
}

}

#endif
