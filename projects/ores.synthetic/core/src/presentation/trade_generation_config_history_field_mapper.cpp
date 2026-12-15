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
#include "ores.synthetic.core/presentation/trade_generation_config_history_field_mapper.hpp"
#include "ores.diff/domain/field_value.hpp"
#include "ores.history.api/domain/provenance_fields.hpp"
#include "ores.platform/time/datetime.hpp"
#include "ores.synthetic.api/domain/trade_generation_config.hpp"
#include <boost/uuid/uuid_io.hpp>
#include <string>
#include <vector>

namespace ores::synthetic::presentation {

std::vector<ores::diff::domain::field_value>
render_trade_generation_config_fields(const domain::trade_generation_config& v) {
    using ores::diff::domain::field_value;
    std::vector<field_value> fields;

    fields.push_back({.name = "ID", .value = boost::uuids::to_string(v.id)});
    fields.push_back({.name = "Party ID", .value = boost::uuids::to_string(v.party_id)});
    fields.push_back({.name = "Name", .value = v.name});
    fields.push_back({.name = "Description", .value = v.description});
    fields.push_back({.name = "Asset Class Code", .value = v.asset_class_code});
    fields.push_back({.name = "Min Tenor Code", .value = v.min_tenor_code});
    fields.push_back({.name = "Max Tenor Code", .value = v.max_tenor_code});
    fields.push_back({.name = "Min Notional", .value = v.min_notional.to_string()});
    fields.push_back({.name = "Max Notional", .value = v.max_notional.to_string()});
    fields.push_back({.name = "As Of Date",
                      .value = ores::platform::time::datetime::to_iso8601_date(v.as_of_date)});
    fields.push_back({.name = "Trades Per Book", .value = std::to_string(v.trades_per_book)});
    fields.push_back(
        {.name = "Structures Per Book", .value = std::to_string(v.structures_per_book)});
    fields.push_back({.name = "Ibor Share", .value = std::to_string(v.ibor_share)});
    fields.push_back({.name = "Enabled", .value = v.enabled ? "true" : "false"});
    fields.push_back({.name = "Reference Curve ID", .value = v.reference_curve_id});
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
