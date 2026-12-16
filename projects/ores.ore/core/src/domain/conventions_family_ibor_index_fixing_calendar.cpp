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
#include "conventions_family_pack.hpp"
#include "conventions_family_units.hpp"
#include "conventions_fields.hpp"
#include "ores.ore.core/domain/calendar_fields.hpp"
#include "ores.ore.core/domain/conventions_mapper.hpp"
#include <algorithm>
#include <string>
#include <utility>
#include <vector>

namespace ores::ore::domain {

using namespace conventions_fields;

namespace conventions_family {

void pack_ibor_index_fixing_calendar(
    const std::vector<refdata::domain::ibor_index_convention_fixing_calendar>& members,
    refdata::messaging::conventions_bundle& bundle,
    int& sequence) {
    for (const auto& m : members)
        pack_row(bundle, "ibor_index_fixing_calendar", sequence++, m);
}

std::pair<std::string, std::string> unpack_ibor_index_fixing_calendar(const package_row& row) {
    auto m = unpack_row<refdata::domain::ibor_index_convention_fixing_calendar>(row);
    return {std::move(m.convention_id), std::move(m.calendar_code)};
}

}

}
