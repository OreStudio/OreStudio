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
#include "ores.synthetic.core/presentation/variance_calibration_input_history_field_mapper.hpp"
#include "ores.diff/domain/field_value.hpp"
#include "ores.history.api/domain/provenance_fields.hpp"
#include "ores.platform/time/datetime.hpp"
#include "ores.synthetic.api/domain/variance_calibration_input.hpp"
#include <boost/uuid/uuid_io.hpp>
#include <string>
#include <vector>

namespace ores::synthetic::presentation {

std::vector<ores::diff::domain::field_value>
render_variance_calibration_input_fields(const domain::variance_calibration_input& v) {
    using ores::diff::domain::field_value;
    std::vector<field_value> fields;

    fields.push_back({.name = "ID", .value = boost::uuids::to_string(v.id)});
    fields.push_back({.name = "Party ID", .value = boost::uuids::to_string(v.party_id)});
    fields.push_back({.name = "Fixing Uri", .value = v.fixing_uri});
    fields.push_back({.name = "Window End",
                      .value = ores::platform::time::datetime::to_iso8601_date(v.window_end)});
    fields.push_back({.name = "Window Days", .value = std::to_string(v.window_days)});
    fields.push_back({.name = "Base Currency Code", .value = v.base_currency_code});
    fields.push_back({.name = "Quote Currency Code", .value = v.quote_currency_code});
    fields.push_back({.name = "Provider Code", .value = v.provider_code});
    fields.push_back({.name = "Inverted", .value = v.inverted ? "true" : "false"});
    fields.push_back({.name = "Policy ID", .value = boost::uuids::to_string(v.policy_id)});
    fields.push_back({.name = "Policy Version", .value = std::to_string(v.policy_version)});
    fields.push_back({.name = "Point Count", .value = std::to_string(v.point_count)});
    fields.push_back({.name = "Used Count", .value = std::to_string(v.used_count)});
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
