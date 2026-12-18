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
#include "ores.http/routes/marketdata/curve_blueprint_removal.hpp"
#include <boost/uuid/uuid_io.hpp>

namespace ores::http::routes::marketdata {

std::optional<std::string> curve_blueprint_removal_refusal(
    const std::vector<ores::refdata::domain::ir_curve_bootstrap_config>& blueprints,
    const boost::uuids::uuid& removed) {
    std::optional<std::string> reader;
    std::string name;
    for (const auto& blueprint : blueprints) {
        if (blueprint.id == removed)
            name = blueprint.name;
        if (blueprint.discount_curve_config_id == removed && (!reader || blueprint.name < *reader))
            reader = blueprint.name;
    }
    if (!reader)
        return std::nullopt;
    if (name.empty())
        name = boost::uuids::to_string(removed);
    return "Cannot remove the curve blueprint " + name + ": " + *reader +
           " discounts off it. Remove the members that read it first.";
}

}
