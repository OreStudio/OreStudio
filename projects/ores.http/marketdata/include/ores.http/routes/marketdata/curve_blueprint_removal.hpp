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
#ifndef ORES_HTTP_ROUTES_MARKETDATA_CURVE_BLUEPRINT_REMOVAL_HPP
#define ORES_HTTP_ROUTES_MARKETDATA_CURVE_BLUEPRINT_REMOVAL_HPP

#include "ores.refdata.api/domain/ir_curve_bootstrap_config.hpp"
#include <boost/uuid/uuid.hpp>
#include <optional>
#include <string>
#include <vector>

namespace ores::http::routes::marketdata {

/**
 * @brief Why a curve blueprint cannot be removed, or nothing when no member
 * discounts off it.
 *
 * The sentence names the first member that does, in the order of the names, so
 * the person knows what to remove first. The store refuses the removal too; this
 * is the refusal that names the member.
 */
[[nodiscard]] std::optional<std::string> curve_blueprint_removal_refusal(
    const std::vector<ores::refdata::domain::ir_curve_bootstrap_config>& blueprints,
    const boost::uuids::uuid& removed);

}

#endif
