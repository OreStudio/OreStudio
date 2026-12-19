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
#include "ores.reporting.core/repository/report_instance_mapper.hpp"
#include "ores.database/repository/mapper_helpers.hpp"
#include "ores.platform/time/datetime.hpp"
#include "ores.reporting.api/domain/report_instance.hpp"
#include "ores.reporting.api/domain/report_instance_json_io.hpp" // IWYU pragma: keep.
#include "ores.reporting.core/repository/report_instance_entity.hpp"
#include <boost/lexical_cast.hpp>
#include <boost/uuid/uuid.hpp>
#include <boost/uuid/uuid_io.hpp>
#include <optional>
#include <vector>

namespace ores::reporting::repository {

using namespace ores::logging;
using namespace ores::database::repository;

domain::report_instance report_instance_mapper::map(const report_instance_entity& v) {
    ORES_LOG_SEV(lg(), trace) << "Mapping db entity: " << v;

    domain::report_instance r;
    r.version = v.version;
    r.tenant_id = v.tenant_id;
    r.id = v.id;
    r.name = v.name;
    r.description = v.description;
    r.party_id = v.party_id;
    r.definition_id = v.definition_id;
    r.kind = v.kind;
    r.run_grant_id = v.run_grant_id;
    r.fsm_state_id = v.fsm_state_id;
    r.trigger_id = v.trigger_id;
    r.output_message = v.output_message;
    r.output_storage_key = v.output_storage_key.value_or("");
    r.started_at = v.started_at;
    r.completed_at = v.completed_at;
    r.priced_at = v.priced_at;
    r.price_note = v.price_note.value_or("");
    r.engine_settings_id = v.engine_settings_id;
    r.engine_settings_version = v.engine_settings_version;
    r.cut_id = v.cut_id;
    r.cut_label = v.cut_label;
    r.cut_kind_code = v.cut_kind_code;
    r.cut_timepoint = v.cut_timepoint;
    r.app_version_id = v.app_version_id;
    r.device = v.device;
    r.parent_instance_id = v.parent_instance_id;
    r.member_role = v.member_role;
    r.modified_by = v.modified_by;
    r.performed_by = v.performed_by;
    r.change_reason_code = v.change_reason_code;
    r.change_commentary = v.change_commentary;
    r.recorded_at = v.valid_from;

    ORES_LOG_SEV(lg(), trace) << "Mapped db entity. Result: " << r;
    return r;
}

report_instance_entity report_instance_mapper::map(const domain::report_instance& v) {
    ORES_LOG_SEV(lg(), trace) << "Mapping domain entity: " << v;

    report_instance_entity r;
    r.id = v.id;
    r.tenant_id = v.tenant_id;
    r.version = v.version;
    r.name = v.name;
    r.description = v.description;
    r.party_id = v.party_id;
    r.definition_id = v.definition_id;
    r.kind = v.kind;
    r.run_grant_id = v.run_grant_id;
    r.fsm_state_id = v.fsm_state_id;
    r.trigger_id = v.trigger_id;
    r.output_message = v.output_message;
    r.output_storage_key =
        v.output_storage_key.empty() ? std::nullopt : std::optional(v.output_storage_key);
    r.started_at = v.started_at;
    r.completed_at = v.completed_at;
    r.priced_at = v.priced_at;
    r.price_note = v.price_note.empty() ? std::nullopt : std::optional(v.price_note);
    r.engine_settings_id = v.engine_settings_id;
    r.engine_settings_version = v.engine_settings_version;
    r.cut_id = v.cut_id;
    r.cut_label = v.cut_label;
    r.cut_kind_code = v.cut_kind_code;
    r.cut_timepoint = v.cut_timepoint;
    r.app_version_id = v.app_version_id;
    r.device = v.device;
    r.parent_instance_id = v.parent_instance_id;
    r.member_role = v.member_role;
    r.modified_by = v.modified_by;
    r.performed_by = v.performed_by;
    r.change_reason_code = v.change_reason_code;
    r.change_commentary = v.change_commentary;

    ORES_LOG_SEV(lg(), trace) << "Mapped domain entity. Result: " << r;
    return r;
}

std::vector<domain::report_instance>
report_instance_mapper::map(const std::vector<report_instance_entity>& v) {
    return map_vector<report_instance_entity, domain::report_instance>(
        v, [](const auto& ve) { return map(ve); }, lg(), "db entities");
}

std::vector<report_instance_entity>
report_instance_mapper::map(const std::vector<domain::report_instance>& v) {
    return map_vector<domain::report_instance, report_instance_entity>(
        v, [](const auto& ve) { return map(ve); }, lg(), "domain entities");
}

}
