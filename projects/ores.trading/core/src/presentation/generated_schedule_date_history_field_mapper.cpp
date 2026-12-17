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
#include "ores.trading.core/presentation/generated_schedule_date_history_field_mapper.hpp"
#include "ores.diff/domain/field_value.hpp"
#include "ores.platform/time/datetime.hpp"
#include "ores.trading.api/domain/generated_schedule_date.hpp"
#include <boost/uuid/uuid_io.hpp>
#include <string>
#include <vector>

namespace ores::trading::presentation {

std::vector<ores::diff::domain::field_value>
render_generated_schedule_date_fields(const domain::generated_schedule_date& v) {
    using ores::diff::domain::field_value;
    std::vector<field_value> fields;

    fields.push_back({.name = "ID", .value = boost::uuids::to_string(v.id)});
    fields.push_back({.name = "Trade ID", .value = boost::uuids::to_string(v.trade_id)});
    fields.push_back({.name = "Owner Role", .value = v.owner_role});
    fields.push_back({.name = "Owner Number", .value = std::to_string(v.owner_number)});
    fields.push_back({.name = "Generated Kind", .value = v.generated_kind});
    fields.push_back({.name = "Sequence Number", .value = std::to_string(v.sequence_number)});
    fields.push_back({.name = "Schedule Date",
                      .value = ores::platform::time::datetime::to_iso8601_date(v.schedule_date)});
    fields.push_back({.name = "Is Regular",
                      .value = v.is_regular ? (*v.is_regular ? "true" : "false") : std::string{}});

    return fields;
}

}
