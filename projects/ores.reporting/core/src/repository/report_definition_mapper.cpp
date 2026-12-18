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
#include "ores.reporting.core/repository/report_definition_mapper.hpp"
#include "ores.database/repository/mapper_helpers.hpp"
#include "ores.reporting.api/domain/report_definition.hpp"
#include "ores.reporting.api/domain/report_definition_json_io.hpp" // IWYU pragma: keep.
#include "ores.reporting.core/repository/report_definition_entity.hpp"
#include <boost/lexical_cast.hpp>
#include <boost/uuid/uuid.hpp>
#include <boost/uuid/uuid_io.hpp>
#include <optional>
#include <vector>

namespace ores::reporting::repository {

using namespace ores::logging;
using namespace ores::database::repository;

domain::report_definition report_definition_mapper::map(const report_definition_entity& v) {
    ORES_LOG_SEV(lg(), trace) << "Mapping db entity: " << v;

    domain::report_definition r;
    r.version = v.version;
    r.tenant_id = v.tenant_id;
    r.id = v.id;
    r.name = v.name;
    r.party_id = v.party_id;
    r.description = v.description;
    r.report_type = v.report_type;
    r.fsm_state_id = v.fsm_state_id;
    r.schedule_expression = v.schedule_expression;
    r.concurrency_policy = v.concurrency_policy;
    r.scheduler_job_id = v.scheduler_job_id;
    r.run_grant_id = v.run_grant_id;
    r.pre_processing = v.pre_processing;
    r.prepared_input_key = v.prepared_input_key.value_or("");
    r.post_processing = v.post_processing;
    r.skipped_families = v.skipped_families;
    r.sensitivity_targets = v.sensitivity_targets;
    r.is_official = v.is_official;
    r.regulatory_book_type = v.regulatory_book_type;
    r.cut_kind_code = v.cut_kind_code;
    r.cut_id = v.cut_id;
    r.app_version_id = v.app_version_id;
    r.device = v.device;
    r.app_id = v.app_id;
    r.modified_by = v.modified_by;
    r.performed_by = v.performed_by;
    r.change_reason_code = v.change_reason_code;
    r.change_commentary = v.change_commentary;
    r.recorded_at = v.valid_from;

    ORES_LOG_SEV(lg(), trace) << "Mapped db entity. Result: " << r;
    return r;
}

report_definition_entity report_definition_mapper::map(const domain::report_definition& v) {
    ORES_LOG_SEV(lg(), trace) << "Mapping domain entity: " << v;

    report_definition_entity r;
    r.id = v.id;
    r.tenant_id = v.tenant_id;
    r.version = v.version;
    r.name = v.name;
    r.party_id = v.party_id;
    r.description = v.description;
    r.report_type = v.report_type;
    r.fsm_state_id = v.fsm_state_id;
    r.schedule_expression = v.schedule_expression;
    r.concurrency_policy = v.concurrency_policy;
    r.scheduler_job_id = v.scheduler_job_id;
    r.run_grant_id = v.run_grant_id;
    r.pre_processing = v.pre_processing;
    r.prepared_input_key =
        v.prepared_input_key.empty() ? std::nullopt : std::optional(v.prepared_input_key);
    r.post_processing = v.post_processing;
    r.skipped_families = v.skipped_families;
    r.sensitivity_targets = v.sensitivity_targets;
    r.is_official = v.is_official;
    r.regulatory_book_type = v.regulatory_book_type;
    r.cut_kind_code = v.cut_kind_code;
    r.cut_id = v.cut_id;
    r.app_version_id = v.app_version_id;
    r.device = v.device;
    r.app_id = v.app_id;
    r.modified_by = v.modified_by;
    r.performed_by = v.performed_by;
    r.change_reason_code = v.change_reason_code;
    r.change_commentary = v.change_commentary;

    ORES_LOG_SEV(lg(), trace) << "Mapped domain entity. Result: " << r;
    return r;
}

std::vector<domain::report_definition>
report_definition_mapper::map(const std::vector<report_definition_entity>& v) {
    return map_vector<report_definition_entity, domain::report_definition>(
        v, [](const auto& ve) { return map(ve); }, lg(), "db entities");
}

std::vector<report_definition_entity>
report_definition_mapper::map(const std::vector<domain::report_definition>& v) {
    return map_vector<domain::report_definition, report_definition_entity>(
        v, [](const auto& ve) { return map(ve); }, lg(), "domain entities");
}

}
