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
#include "ores.refdata.core/presentation/ir_curve_bootstrap_config_history_field_mapper.hpp"
#include "ores.diff/domain/field_value.hpp"
#include "ores.history.api/domain/provenance_fields.hpp"
#include "ores.platform/time/datetime.hpp"
#include "ores.refdata.api/domain/ir_curve_bootstrap_config.hpp"
#include <boost/uuid/uuid_io.hpp>
#include <string>
#include <vector>

namespace ores::refdata::presentation {

std::vector<ores::diff::domain::field_value>
render_ir_curve_bootstrap_config_fields(const domain::ir_curve_bootstrap_config& v) {
    using ores::diff::domain::field_value;
    std::vector<field_value> fields;

    fields.push_back({.name = "ID", .value = boost::uuids::to_string(v.id)});
    fields.push_back(
        {.name = "Output Series ID", .value = boost::uuids::to_string(v.output_series_id)});
    fields.push_back({.name = "Party ID", .value = boost::uuids::to_string(v.party_id)});
    fields.push_back({.name = "Name", .value = v.name});
    fields.push_back({.name = "Currency Code", .value = v.currency_code});
    fields.push_back({.name = "Index Tenor", .value = v.index_tenor});
    fields.push_back({.name = "Curve Family Role", .value = v.curve_family_role});
    fields.push_back({.name = "Funding Basis Code", .value = v.funding_basis_code});
    fields.push_back({.name = "Discount Curve Config ID",
                      .value = v.discount_curve_config_id ?
                                   boost::uuids::to_string(*v.discount_curve_config_id) :
                                   std::string{}});
    fields.push_back({.name = "Foreign Anchor Config ID",
                      .value = v.foreign_anchor_config_id ?
                                   boost::uuids::to_string(*v.foreign_anchor_config_id) :
                                   std::string{}});
    fields.push_back({.name = "Index Curve Config ID",
                      .value = v.index_curve_config_id ?
                                   boost::uuids::to_string(*v.index_curve_config_id) :
                                   std::string{}});
    fields.push_back({.name = "Interpolation Method", .value = v.interpolation_method});
    fields.push_back({.name = "Day Count Convention", .value = v.day_count_convention});
    fields.push_back({.name = "Tenor Convention Code", .value = v.tenor_convention_code});
    fields.push_back({.name = "Split Tenor Code", .value = v.split_tenor_code});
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
