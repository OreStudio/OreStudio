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
#include "ores.trading.core/repository/generated_schedule_mapper.hpp"
#include "ores.database/repository/mapper_helpers.hpp"
#include "ores.platform/time/datetime.hpp"
#include "ores.trading.api/domain/generated_schedule.hpp"
#include "ores.trading.api/domain/generated_schedule_json_io.hpp" // IWYU pragma: keep.
#include "ores.trading.core/repository/generated_schedule_entity.hpp"
#include <boost/lexical_cast.hpp>
#include <boost/uuid/uuid.hpp>
#include <boost/uuid/uuid_io.hpp>
#include <chrono>
#include <string>
#include <string_view>
#include <vector>

namespace ores::trading::repository {

using namespace ores::logging;
using namespace ores::database::repository;

domain::generated_schedule generated_schedule_mapper::map(const generated_schedule_entity& v) {
    ORES_LOG_SEV(lg(), trace) << "Mapping db entity: " << v;

    domain::generated_schedule r;
    r.version = v.version;
    r.tenant_id = v.tenant_id;
    r.trade_id = v.trade_id;
    r.owner_role = v.owner_role;
    r.owner_number = v.owner_number;
    r.generated_kind = v.generated_kind;
    r.source_schedule_role = v.source_schedule_role;
    r.source_sequence_number = v.source_sequence_number;
    r.horizon_first = v.horizon_first;
    r.horizon_last = v.horizon_last;
    r.calendar_codes = v.calendar_codes;
    r.computed_at = v.computed_at;
    r.is_stale = v.is_stale;
    r.modified_by = v.modified_by;
    r.performed_by = v.performed_by;
    r.change_reason_code = v.change_reason_code;
    r.change_commentary = v.change_commentary;
    r.recorded_at = v.valid_from;

    ORES_LOG_SEV(lg(), trace) << "Mapped db entity. Result: " << r;
    return r;
}

generated_schedule_entity generated_schedule_mapper::map(const domain::generated_schedule& v) {
    ORES_LOG_SEV(lg(), trace) << "Mapping domain entity: " << v;

    generated_schedule_entity r;
    r.trade_id = v.trade_id;
    r.owner_role = v.owner_role;
    r.owner_number = v.owner_number;
    r.generated_kind = v.generated_kind;
    r.tenant_id = v.tenant_id;
    r.version = v.version;
    r.source_schedule_role = v.source_schedule_role;
    r.source_sequence_number = v.source_sequence_number;
    r.horizon_first = v.horizon_first;
    r.horizon_last = v.horizon_last;
    r.calendar_codes = v.calendar_codes;
    r.computed_at = v.computed_at;
    r.is_stale = v.is_stale;
    r.modified_by = v.modified_by;
    r.performed_by = v.performed_by;
    r.change_reason_code = v.change_reason_code;
    r.change_commentary = v.change_commentary;

    ORES_LOG_SEV(lg(), trace) << "Mapped domain entity. Result: " << r;
    return r;
}

std::vector<domain::generated_schedule>
generated_schedule_mapper::map(const std::vector<generated_schedule_entity>& v) {
    return map_vector<generated_schedule_entity, domain::generated_schedule>(
        v, [](const auto& ve) { return map(ve); }, lg(), "db entities");
}

std::vector<generated_schedule_entity>
generated_schedule_mapper::map(const std::vector<domain::generated_schedule>& v) {
    return map_vector<domain::generated_schedule, generated_schedule_entity>(
        v, [](const auto& ve) { return map(ve); }, lg(), "domain entities");
}

}
