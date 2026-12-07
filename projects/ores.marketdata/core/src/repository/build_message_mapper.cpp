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
#include "ores.marketdata.core/repository/build_message_mapper.hpp"
#include "ores.database/repository/mapper_helpers.hpp"
#include "ores.marketdata.api/domain/build_message.hpp"
#include "ores.marketdata.api/domain/build_message_json_io.hpp" // IWYU pragma: keep.
#include "ores.marketdata.core/repository/build_message_entity.hpp"
#include "ores.platform/time/datetime.hpp"
#include <boost/lexical_cast.hpp>
#include <boost/uuid/uuid.hpp>
#include <boost/uuid/uuid_io.hpp>
#include <chrono>
#include <string_view>
#include <vector>

namespace ores::marketdata::repository {

using namespace ores::logging;
using namespace ores::database::repository;

domain::build_message build_message_mapper::map(const build_message_entity& v) {
    ORES_LOG_SEV(lg(), trace) << "Mapping db entity: " << v;

    domain::build_message r;
    r.version = v.version;
    r.tenant_id = v.tenant_id;
    r.id = v.id;
    r.party_id = v.party_id;
    r.kind_code = v.kind_code;
    r.subject_key = v.subject_key;
    r.built_at = v.built_at;
    r.as_of = v.as_of;
    r.severity_code = v.severity_code;
    r.step_code = v.step_code;
    r.code = v.code;
    r.message = v.message;
    r.modified_by = v.modified_by;
    r.performed_by = v.performed_by;
    r.change_reason_code = v.change_reason_code;
    r.change_commentary = v.change_commentary;
    r.recorded_at = v.valid_from;

    ORES_LOG_SEV(lg(), trace) << "Mapped db entity. Result: " << r;
    return r;
}

build_message_entity build_message_mapper::map(const domain::build_message& v) {
    ORES_LOG_SEV(lg(), trace) << "Mapping domain entity: " << v;

    build_message_entity r;
    r.id = v.id;
    r.tenant_id = v.tenant_id;
    r.version = v.version;
    r.party_id = v.party_id;
    r.kind_code = v.kind_code;
    r.subject_key = v.subject_key;
    r.built_at = v.built_at;
    r.as_of = v.as_of;
    r.severity_code = v.severity_code;
    r.step_code = v.step_code;
    r.code = v.code;
    r.message = v.message;
    r.modified_by = v.modified_by;
    r.performed_by = v.performed_by;
    r.change_reason_code = v.change_reason_code;
    r.change_commentary = v.change_commentary;

    ORES_LOG_SEV(lg(), trace) << "Mapped domain entity. Result: " << r;
    return r;
}

std::vector<domain::build_message>
build_message_mapper::map(const std::vector<build_message_entity>& v) {
    return map_vector<build_message_entity, domain::build_message>(
        v, [](const auto& ve) { return map(ve); }, lg(), "db entities");
}

std::vector<build_message_entity>
build_message_mapper::map(const std::vector<domain::build_message>& v) {
    return map_vector<domain::build_message, build_message_entity>(
        v, [](const auto& ve) { return map(ve); }, lg(), "domain entities");
}

}
