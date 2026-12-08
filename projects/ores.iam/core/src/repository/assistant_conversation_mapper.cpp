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
 * Template: cpp_domain_type_mapper.cpp.mustache
 * To modify, update the template and regenerate.
 */
#include "ores.iam.core/repository/assistant_conversation_mapper.hpp"
#include "ores.database/repository/mapper_helpers.hpp"
#include "ores.iam.api/domain/assistant_conversation.hpp"
#include "ores.iam.api/domain/assistant_conversation_json_io.hpp" // IWYU pragma: keep.
#include "ores.iam.core/repository/assistant_conversation_entity.hpp"
#include "ores.platform/time/datetime.hpp"
#include <chrono>
#include <string_view>
#include <vector>

namespace ores::iam::repository {

using namespace ores::logging;
using namespace ores::database::repository;

domain::assistant_conversation
assistant_conversation_mapper::map(const assistant_conversation_entity& v) {
    ORES_LOG_SEV(lg(), trace) << "Mapping db entity: " << v;

    domain::assistant_conversation r;
    r.id = v.id;
    r.tenant_id = v.tenant_id;
    r.party_id = v.party_id;
    r.account_id = v.account_id;
    r.title = v.title;
    r.created_at = v.created_at;
    r.updated_at = v.updated_at;

    ORES_LOG_SEV(lg(), trace) << "Mapped db entity. Result: " << r;
    return r;
}

assistant_conversation_entity
assistant_conversation_mapper::map(const domain::assistant_conversation& v) {
    ORES_LOG_SEV(lg(), trace) << "Mapping domain entity: " << v;

    assistant_conversation_entity r;
    r.id = v.id;
    r.tenant_id = v.tenant_id;
    r.party_id = v.party_id;
    r.account_id = v.account_id;
    r.title = v.title;
    r.created_at = v.created_at;
    r.updated_at = v.updated_at;

    ORES_LOG_SEV(lg(), trace) << "Mapped domain entity. Result: " << r;
    return r;
}

std::vector<domain::assistant_conversation>
assistant_conversation_mapper::map(const std::vector<assistant_conversation_entity>& v) {
    return map_vector<assistant_conversation_entity, domain::assistant_conversation>(
        v, [](const auto& ve) { return map(ve); }, lg(), "db entities");
}

std::vector<assistant_conversation_entity>
assistant_conversation_mapper::map(const std::vector<domain::assistant_conversation>& v) {
    return map_vector<domain::assistant_conversation, assistant_conversation_entity>(
        v, [](const auto& ve) { return map(ve); }, lg(), "domain entities");
}

}
