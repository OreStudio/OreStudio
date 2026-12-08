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
 * Template: cpp_domain_type_entity.hpp.mustache
 * To modify, update the template and regenerate.
 */
#ifndef ORES_IAM_CORE_REPOSITORY_ASSISTANT_TURN_ENTITY_HPP
#define ORES_IAM_CORE_REPOSITORY_ASSISTANT_TURN_ENTITY_HPP

#include "ores.database/query_builder/columns.hpp"
#include "ores.database/repository/db_types.hpp"
#include "ores.iam.core/export.hpp"
#include <chrono>
#include <optional>
#include <ostream>
#include <string>

namespace ores::iam::repository {

using db_timestamp = ores::database::repository::db_timestamp;

/**
 * @brief Represents a assistant turn in the database.
 *
 * Each member holds the type its column has, so the layer binds and reads it
 * in the binary format and the mapper copies it to the domain member. A column
 * whose type the layer has no codec for keeps its text, and the mapper converts
 * it.
 */
struct assistant_turn_entity {
    constexpr static const char* schema = "public";
    constexpr static const char* tablename = "ores_iam_assistant_turns_tbl";

    std::string id;
    std::string conversation_id;
    int ord = 0;
    std::string tenant_id;
    std::string question;
    db_timestamp asked_at;
    std::string retrieval;
    std::string answer;
    std::string thought;
    std::string status;
    std::string done;
    std::string failure;
    std::string model;
    db_timestamp updated_at;

    /**
     * @brief The columns of the table, named as the members, with the key.
     */
    static constexpr auto columns() {
        using e = assistant_turn_entity;
        namespace query_builder = ores::database::query_builder;
        return query_builder::columns<e>() | query_builder::key("id", &e::id) |
               query_builder::bind("conversation_id", &e::conversation_id) |
               query_builder::bind("ord", &e::ord) |
               query_builder::bind("tenant_id", &e::tenant_id) |
               query_builder::bind("question", &e::question) |
               query_builder::bind("asked_at", &e::asked_at) |
               query_builder::bind("retrieval", &e::retrieval) |
               query_builder::bind("answer", &e::answer) |
               query_builder::bind("thought", &e::thought) |
               query_builder::bind("status", &e::status) | query_builder::bind("done", &e::done) |
               query_builder::bind("failure", &e::failure) |
               query_builder::bind("model", &e::model) |
               query_builder::bind("updated_at", &e::updated_at);
    }
};

ORES_IAM_CORE_EXPORT std::ostream& operator<<(std::ostream& s, const assistant_turn_entity& v);

}

#endif
