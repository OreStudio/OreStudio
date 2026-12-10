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
#include "ores.synthetic.core/presentation/ir_curve_generation_config_history_field_mapper.hpp"
#include "ores.diff/domain/field_value.hpp"
#include "ores.history.api/domain/provenance_fields.hpp"
#include "ores.platform/time/datetime.hpp"
#include "ores.synthetic.api/domain/ir_curve_generation_config.hpp"
#include <boost/uuid/uuid_io.hpp>
#include <string>
#include <vector>

namespace ores::synthetic::presentation {

std::vector<ores::diff::domain::field_value>
render_ir_curve_generation_config_fields(const domain::ir_curve_generation_config& v) {
    using ores::diff::domain::field_value;
    std::vector<field_value> fields;

    fields.push_back({.name = "ID", .value = boost::uuids::to_string(v.id)});
    fields.push_back({.name = "Party ID", .value = boost::uuids::to_string(v.party_id)});
    fields.push_back({.name = "Config ID", .value = boost::uuids::to_string(v.config_id)});
    fields.push_back({.name = "Currency Code", .value = v.currency_code});
    fields.push_back({.name = "Index Family", .value = v.index_family});
    fields.push_back({.name = "Tenor", .value = v.tenor});
    fields.push_back({.name = "Role", .value = v.role});
    fields.push_back({.name = "Process Type", .value = v.process_type});
    fields.push_back({.name = "Ticks Per Hour", .value = std::to_string(v.ticks_per_hour)});
    fields.push_back({.name = "Enabled", .value = v.enabled ? "true" : "false"});
    fields.push_back({.name = "Auto Start", .value = v.auto_start ? "true" : "false"});
    fields.push_back({.name = "Price Source", .value = v.price_source});
    fields.push_back({.name = "Rate Source", .value = v.rate_source});
    fields.push_back({.name = "Derived Spread Basis Points",
                      .value = std::to_string(v.derived_spread_basis_points)});
    fields.push_back({.name = "Derived Spread Source", .value = v.derived_spread_source});
    fields.push_back(
        {.name = "Xccy Basis Basis Points", .value = std::to_string(v.xccy_basis_basis_points)});
    fields.push_back({.name = "Xccy Basis Source", .value = v.xccy_basis_source});
    fields.push_back({.name = "Description", .value = v.description});
    fields.push_back(
        {.name = "Fixed Leg Payment Frequency Code", .value = v.fixed_leg_payment_frequency_code});
    fields.push_back({.name = "Source Name", .value = v.source_name});
    fields.push_back(
        {.name = "Folder ID",
         .value = v.folder_id ? boost::uuids::to_string(*v.folder_id) : std::string{}});
    fields.push_back({.name = "Asset Class Code", .value = v.asset_class_code});
    fields.push_back({.name = "Arrival Mode", .value = v.arrival_mode});
    fields.push_back({.name = "Branching Ratio", .value = std::to_string(v.branching_ratio)});
    fields.push_back({.name = "Decay", .value = std::to_string(v.decay)});
    fields.push_back({.name = "Sensitivity", .value = std::to_string(v.sensitivity)});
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
