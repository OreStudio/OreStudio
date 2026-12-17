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
#include "ores.synthetic.core/repository/cap_floor_vol_surface_feed_mapper.hpp"
#include "ores.database/repository/mapper_helpers.hpp"
#include "ores.synthetic.api/domain/cap_floor_vol_surface_feed.hpp"
#include "ores.synthetic.api/domain/cap_floor_vol_surface_feed_json_io.hpp" // IWYU pragma: keep.
#include "ores.synthetic.core/repository/cap_floor_vol_surface_feed_entity.hpp"
#include <boost/lexical_cast.hpp>
#include <boost/uuid/uuid.hpp>
#include <boost/uuid/uuid_io.hpp>
#include <optional>
#include <vector>

namespace ores::synthetic::repository {

using namespace ores::logging;
using namespace ores::database::repository;

domain::cap_floor_vol_surface_feed
cap_floor_vol_surface_feed_mapper::map(const cap_floor_vol_surface_feed_entity& v) {
    ORES_LOG_SEV(lg(), trace) << "Mapping db entity: " << v;

    domain::cap_floor_vol_surface_feed r;
    r.version = v.version;
    r.tenant_id = v.tenant_id;
    r.id = v.id;
    r.party_id = v.party_id;
    r.config_id = v.config_id;
    r.index_name = v.index_name;
    r.currency_code = v.currency_code;
    r.source_name = v.source_name;
    r.ticks_per_hour = v.ticks_per_hour;
    r.enabled = v.enabled;
    r.auto_start = v.auto_start;
    r.folder_id = v.folder_id;
    r.asset_class_code = v.asset_class_code;
    r.arrival_mode = v.arrival_mode;
    r.branching_ratio = v.branching_ratio;
    r.decay = v.decay;
    r.sensitivity = v.sensitivity;
    r.index_tenor = v.index_tenor;
    r.rate_computation_period = v.rate_computation_period;
    r.maturities = v.maturities;
    r.strikes = v.strikes;
    r.curve_name = v.curve_name;
    r.index_curve_name = v.index_curve_name;
    r.modified_by = v.modified_by;
    r.performed_by = v.performed_by;
    r.change_reason_code = v.change_reason_code;
    r.change_commentary = v.change_commentary;
    r.recorded_at = v.valid_from;

    ORES_LOG_SEV(lg(), trace) << "Mapped db entity. Result: " << r;
    return r;
}

cap_floor_vol_surface_feed_entity
cap_floor_vol_surface_feed_mapper::map(const domain::cap_floor_vol_surface_feed& v) {
    ORES_LOG_SEV(lg(), trace) << "Mapping domain entity: " << v;

    cap_floor_vol_surface_feed_entity r;
    r.id = v.id;
    r.tenant_id = v.tenant_id;
    r.version = v.version;
    r.party_id = v.party_id;
    r.config_id = v.config_id;
    r.index_name = v.index_name;
    r.currency_code = v.currency_code;
    r.source_name = v.source_name;
    r.ticks_per_hour = v.ticks_per_hour;
    r.enabled = v.enabled;
    r.auto_start = v.auto_start;
    r.folder_id = v.folder_id;
    r.asset_class_code = v.asset_class_code;
    r.arrival_mode = v.arrival_mode;
    r.branching_ratio = v.branching_ratio;
    r.decay = v.decay;
    r.sensitivity = v.sensitivity;
    r.index_tenor = v.index_tenor;
    r.rate_computation_period = v.rate_computation_period;
    r.maturities = v.maturities;
    r.strikes = v.strikes;
    r.curve_name = v.curve_name;
    r.index_curve_name = v.index_curve_name;
    r.modified_by = v.modified_by;
    r.performed_by = v.performed_by;
    r.change_reason_code = v.change_reason_code;
    r.change_commentary = v.change_commentary;

    ORES_LOG_SEV(lg(), trace) << "Mapped domain entity. Result: " << r;
    return r;
}

std::vector<domain::cap_floor_vol_surface_feed>
cap_floor_vol_surface_feed_mapper::map(const std::vector<cap_floor_vol_surface_feed_entity>& v) {
    return map_vector<cap_floor_vol_surface_feed_entity, domain::cap_floor_vol_surface_feed>(
        v, [](const auto& ve) { return map(ve); }, lg(), "db entities");
}

std::vector<cap_floor_vol_surface_feed_entity>
cap_floor_vol_surface_feed_mapper::map(const std::vector<domain::cap_floor_vol_surface_feed>& v) {
    return map_vector<domain::cap_floor_vol_surface_feed, cap_floor_vol_surface_feed_entity>(
        v, [](const auto& ve) { return map(ve); }, lg(), "domain entities");
}

}
