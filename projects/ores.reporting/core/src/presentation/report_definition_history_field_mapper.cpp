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
 * Template: cpp_history_field_mapper.cpp.mustache
 * To modify, update the template and regenerate.
 */
#include "ores.reporting.core/presentation/report_definition_history_field_mapper.hpp"
#include "ores.diff/domain/field_value.hpp"
#include "ores.history.api/domain/provenance_fields.hpp"
#include "ores.platform/time/datetime.hpp"
#include "ores.reporting.api/domain/report_definition.hpp"
#include <boost/uuid/uuid_io.hpp>
#include <string>
#include <vector>

namespace ores::reporting::presentation {

std::vector<ores::diff::domain::field_value>
render_report_definition_fields(const domain::report_definition& v) {
    using ores::diff::domain::field_value;
    std::vector<field_value> fields;

    fields.push_back({.name = "ID", .value = boost::uuids::to_string(v.id)});
    fields.push_back({.name = "Name", .value = v.name});
    fields.push_back({.name = "Party ID", .value = boost::uuids::to_string(v.party_id)});
    fields.push_back({.name = "Description", .value = v.description});
    fields.push_back({.name = "Report Type", .value = v.report_type});
    fields.push_back(
        {.name = "Fsm State ID",
         .value = v.fsm_state_id ? boost::uuids::to_string(*v.fsm_state_id) : std::string{}});
    fields.push_back({.name = "Schedule Expression", .value = v.schedule_expression});
    fields.push_back({.name = "Concurrency Policy", .value = v.concurrency_policy});
    fields.push_back({.name = "Scheduler Job ID",
                      .value = v.scheduler_job_id ? boost::uuids::to_string(*v.scheduler_job_id) :
                                                    std::string{}});
    fields.push_back(
        {.name = "Run Grant ID",
         .value = v.run_grant_id ? boost::uuids::to_string(*v.run_grant_id) : std::string{}});
    fields.push_back({.name = "Pre Processing", .value = v.pre_processing});
    fields.push_back({.name = "Prepared Input Key", .value = v.prepared_input_key});
    fields.push_back({.name = "Post Processing", .value = v.post_processing});
    fields.push_back({.name = "Skipped Families", .value = v.skipped_families});
    fields.push_back({.name = "Sensitivity Targets", .value = v.sensitivity_targets});
    fields.push_back({.name = "Is Official", .value = v.is_official ? "true" : "false"});
    fields.push_back(
        {.name = "Regulatory Book Type", .value = v.regulatory_book_type.value_or(std::string{})});
    fields.push_back({.name = "Cut Kind Code", .value = v.cut_kind_code.value_or(std::string{})});
    fields.push_back(
        {.name = "Cut ID", .value = v.cut_id ? boost::uuids::to_string(*v.cut_id) : std::string{}});
    fields.push_back(
        {.name = "App Version ID",
         .value = v.app_version_id ? boost::uuids::to_string(*v.app_version_id) : std::string{}});
    fields.push_back({.name = "Device", .value = v.device.value_or(std::string{})});
    fields.push_back(
        {.name = "App ID", .value = v.app_id ? boost::uuids::to_string(*v.app_id) : std::string{}});
    using ores::history::domain::provenance_fields;
    fields.push_back({.name = provenance_fields::modified_by, .value = v.modified_by});
    fields.push_back({.name = provenance_fields::performed_by, .value = v.performed_by});
    fields.push_back(
        {.name = provenance_fields::change_reason_code, .value = v.change_reason_code});
    fields.push_back({.name = provenance_fields::change_commentary, .value = v.change_commentary});
    fields.push_back({.name = provenance_fields::recorded_at,
                      .value = ores::platform::time::datetime::to_iso8601_utc(v.recorded_at)});

    return fields;
}

}
