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
 * Template: cpp_domain_type_mapper.cpp.mustache
 * To modify, update the template and regenerate.
 */
#include "ores.refdata.core/repository/ir_vol_surface_blueprint_mapper.hpp"
#include "ores.database/repository/mapper_helpers.hpp"
#include "ores.refdata.api/domain/ir_vol_surface_blueprint.hpp"
#include "ores.refdata.api/domain/ir_vol_surface_blueprint_json_io.hpp" // IWYU pragma: keep.
#include "ores.refdata.core/repository/ir_vol_surface_blueprint_entity.hpp"
#include <boost/lexical_cast.hpp>
#include <boost/uuid/uuid.hpp>
#include <boost/uuid/uuid_io.hpp>
#include <vector>

namespace ores::refdata::repository {

using namespace ores::logging;
using namespace ores::database::repository;

domain::ir_vol_surface_blueprint
ir_vol_surface_blueprint_mapper::map(const ir_vol_surface_blueprint_entity& v) {
    ORES_LOG_SEV(lg(), trace) << "Mapping db entity: " << v;

    domain::ir_vol_surface_blueprint r;
    r.version = v.version;
    r.tenant_id = v.tenant_id;
    r.id = v.id;
    r.output_series_id = v.output_series_id;
    r.party_id = v.party_id;
    r.name = v.name;
    r.currency_code = v.currency_code;
    r.volatility_type = v.volatility_type;
    r.shift = v.shift;
    r.smile_model = v.smile_model;
    r.expiry_interpolation = v.expiry_interpolation;
    r.source_series_id = v.source_series_id;
    r.output_expiries = v.output_expiries;
    r.output_terms = v.output_terms;
    r.output_strike_levels = v.output_strike_levels;
    r.modified_by = v.modified_by;
    r.performed_by = v.performed_by;
    r.change_reason_code = v.change_reason_code;
    r.change_commentary = v.change_commentary;
    r.recorded_at = v.valid_from;

    ORES_LOG_SEV(lg(), trace) << "Mapped db entity. Result: " << r;
    return r;
}

ir_vol_surface_blueprint_entity
ir_vol_surface_blueprint_mapper::map(const domain::ir_vol_surface_blueprint& v) {
    ORES_LOG_SEV(lg(), trace) << "Mapping domain entity: " << v;

    ir_vol_surface_blueprint_entity r;
    r.id = v.id;
    r.tenant_id = v.tenant_id;
    r.version = v.version;
    r.output_series_id = v.output_series_id;
    r.party_id = v.party_id;
    r.name = v.name;
    r.currency_code = v.currency_code;
    r.volatility_type = v.volatility_type;
    r.shift = v.shift;
    r.smile_model = v.smile_model;
    r.expiry_interpolation = v.expiry_interpolation;
    r.source_series_id = v.source_series_id;
    r.output_expiries = v.output_expiries;
    r.output_terms = v.output_terms;
    r.output_strike_levels = v.output_strike_levels;
    r.modified_by = v.modified_by;
    r.performed_by = v.performed_by;
    r.change_reason_code = v.change_reason_code;
    r.change_commentary = v.change_commentary;

    ORES_LOG_SEV(lg(), trace) << "Mapped domain entity. Result: " << r;
    return r;
}

std::vector<domain::ir_vol_surface_blueprint>
ir_vol_surface_blueprint_mapper::map(const std::vector<ir_vol_surface_blueprint_entity>& v) {
    return map_vector<ir_vol_surface_blueprint_entity, domain::ir_vol_surface_blueprint>(
        v, [](const auto& ve) { return map(ve); }, lg(), "db entities");
}

std::vector<ir_vol_surface_blueprint_entity>
ir_vol_surface_blueprint_mapper::map(const std::vector<domain::ir_vol_surface_blueprint>& v) {
    return map_vector<domain::ir_vol_surface_blueprint, ir_vol_surface_blueprint_entity>(
        v, [](const auto& ve) { return map(ve); }, lg(), "domain entities");
}

}
