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
#include "ores.reporting.core/presentation/report_instance_history_field_mapper.hpp"
#include "ores.diff/domain/field_value.hpp"
#include "ores.history.api/domain/provenance_fields.hpp"
#include "ores.platform/time/datetime.hpp"
#include "ores.reporting.api/domain/report_instance.hpp"
#include <boost/uuid/uuid_io.hpp>
#include <string>
#include <vector>

namespace ores::reporting::presentation {

std::vector<ores::diff::domain::field_value>
render_report_instance_fields(const domain::report_instance& v) {
    using ores::diff::domain::field_value;
    std::vector<field_value> fields;

    fields.push_back({.name = "ID", .value = boost::uuids::to_string(v.id)});
    fields.push_back({.name = "Name", .value = v.name});
    fields.push_back({.name = "Description", .value = v.description});
    fields.push_back({.name = "Party ID", .value = boost::uuids::to_string(v.party_id)});
    fields.push_back({.name = "Definition ID", .value = boost::uuids::to_string(v.definition_id)});
    fields.push_back({.name = "Kind", .value = v.kind});
    fields.push_back(
        {.name = "Run Grant ID",
         .value = v.run_grant_id ? boost::uuids::to_string(*v.run_grant_id) : std::string{}});
    fields.push_back(
        {.name = "Fsm State ID",
         .value = v.fsm_state_id ? boost::uuids::to_string(*v.fsm_state_id) : std::string{}});
    fields.push_back({.name = "Trigger ID", .value = boost::uuids::to_string(v.trigger_id)});
    fields.push_back({.name = "Output Message", .value = v.output_message});
    fields.push_back({.name = "Output Storage Key", .value = v.output_storage_key});
    fields.push_back({.name = "Started At",
                      .value = v.started_at ?
                                   ores::platform::time::datetime::to_iso8601_utc(*v.started_at) :
                                   std::string{}});
    fields.push_back({.name = "Completed At",
                      .value = v.completed_at ?
                                   ores::platform::time::datetime::to_iso8601_utc(*v.completed_at) :
                                   std::string{}});
    fields.push_back({.name = "Priced At",
                      .value = v.priced_at ?
                                   ores::platform::time::datetime::to_iso8601_utc(*v.priced_at) :
                                   std::string{}});
    fields.push_back({.name = "Price Note", .value = v.price_note});
    fields.push_back({.name = "Engine Settings ID",
                      .value = v.engine_settings_id ?
                                   boost::uuids::to_string(*v.engine_settings_id) :
                                   std::string{}});
    fields.push_back({.name = "Engine Settings Version",
                      .value = v.engine_settings_version ?
                                   std::to_string(*v.engine_settings_version) :
                                   std::string{}});
    fields.push_back(
        {.name = "Cut ID", .value = v.cut_id ? boost::uuids::to_string(*v.cut_id) : std::string{}});
    fields.push_back({.name = "Cut Label", .value = v.cut_label.value_or(std::string{})});
    fields.push_back({.name = "Cut Kind Code", .value = v.cut_kind_code.value_or(std::string{})});
    fields.push_back({.name = "Cut Timepoint",
                      .value = v.cut_timepoint ? ores::platform::time::datetime::to_iso8601_utc(
                                                     *v.cut_timepoint) :
                                                 std::string{}});
    fields.push_back(
        {.name = "App Version ID",
         .value = v.app_version_id ? boost::uuids::to_string(*v.app_version_id) : std::string{}});
    fields.push_back({.name = "Device", .value = v.device.value_or(std::string{})});
    fields.push_back({.name = "Parent Instance ID",
                      .value = v.parent_instance_id ?
                                   boost::uuids::to_string(*v.parent_instance_id) :
                                   std::string{}});
    fields.push_back({.name = "Member Role", .value = v.member_role.value_or(std::string{})});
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
