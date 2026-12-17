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
#include "ores.marketdata.core/repository/surface_resolution_mapper.hpp"
#include "ores.database/repository/mapper_helpers.hpp"
#include "ores.marketdata.api/domain/surface_resolution.hpp"
#include "ores.marketdata.api/domain/surface_resolution_json_io.hpp" // IWYU pragma: keep.
#include "ores.marketdata.core/repository/surface_resolution_entity.hpp"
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

domain::surface_resolution surface_resolution_mapper::map(const surface_resolution_entity& v) {
    ORES_LOG_SEV(lg(), trace) << "Mapping db entity: " << v;

    domain::surface_resolution r;
    r.version = v.version;
    r.tenant_id = v.tenant_id;
    r.id = v.id;
    r.blueprint_id = v.blueprint_id;
    r.as_of = v.as_of;
    r.target = v.target;
    r.resolution_kind = v.resolution_kind;
    r.party_id = v.party_id;
    r.surface_kind = v.surface_kind;
    r.value = v.value;
    r.modified_by = v.modified_by;
    r.performed_by = v.performed_by;
    r.change_reason_code = v.change_reason_code;
    r.change_commentary = v.change_commentary;
    r.recorded_at = v.valid_from;

    ORES_LOG_SEV(lg(), trace) << "Mapped db entity. Result: " << r;
    return r;
}

surface_resolution_entity surface_resolution_mapper::map(const domain::surface_resolution& v) {
    ORES_LOG_SEV(lg(), trace) << "Mapping domain entity: " << v;

    surface_resolution_entity r;
    r.id = v.id;
    r.tenant_id = v.tenant_id;
    r.version = v.version;
    r.blueprint_id = v.blueprint_id;
    r.as_of = v.as_of;
    r.target = v.target;
    r.resolution_kind = v.resolution_kind;
    r.party_id = v.party_id;
    r.surface_kind = v.surface_kind;
    r.value = v.value;
    r.modified_by = v.modified_by;
    r.performed_by = v.performed_by;
    r.change_reason_code = v.change_reason_code;
    r.change_commentary = v.change_commentary;

    ORES_LOG_SEV(lg(), trace) << "Mapped domain entity. Result: " << r;
    return r;
}

std::vector<domain::surface_resolution>
surface_resolution_mapper::map(const std::vector<surface_resolution_entity>& v) {
    return map_vector<surface_resolution_entity, domain::surface_resolution>(
        v, [](const auto& ve) { return map(ve); }, lg(), "db entities");
}

std::vector<surface_resolution_entity>
surface_resolution_mapper::map(const std::vector<domain::surface_resolution>& v) {
    return map_vector<domain::surface_resolution, surface_resolution_entity>(
        v, [](const auto& ve) { return map(ve); }, lg(), "domain entities");
}

}
