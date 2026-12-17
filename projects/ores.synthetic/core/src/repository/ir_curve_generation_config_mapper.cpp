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
#include "ores.synthetic.core/repository/ir_curve_generation_config_mapper.hpp"
#include "ores.database/repository/mapper_helpers.hpp"
#include "ores.synthetic.api/domain/ir_curve_generation_config.hpp"
#include "ores.synthetic.api/domain/ir_curve_generation_config_json_io.hpp" // IWYU pragma: keep.
#include "ores.synthetic.core/repository/ir_curve_generation_config_entity.hpp"
#include <boost/lexical_cast.hpp>
#include <boost/uuid/uuid.hpp>
#include <boost/uuid/uuid_io.hpp>
#include <optional>
#include <vector>

namespace ores::synthetic::repository {

using namespace ores::logging;
using namespace ores::database::repository;

domain::ir_curve_generation_config
ir_curve_generation_config_mapper::map(const ir_curve_generation_config_entity& v) {
    ORES_LOG_SEV(lg(), trace) << "Mapping db entity: " << v;

    domain::ir_curve_generation_config r;
    r.version = v.version;
    r.tenant_id = v.tenant_id;
    r.id = v.id;
    r.party_id = v.party_id;
    r.config_id = v.config_id;
    r.currency_code = v.currency_code;
    r.index_family = v.index_family;
    r.tenor = v.tenor;
    r.role = v.role;
    r.process_type = v.process_type;
    r.ticks_per_hour = v.ticks_per_hour;
    r.enabled = v.enabled;
    r.auto_start = v.auto_start;
    r.price_source = v.price_source;
    r.rate_source = v.rate_source;
    r.derived_spread_basis_points = v.derived_spread_basis_points;
    r.derived_spread_source = v.derived_spread_source.value_or("");
    r.xccy_basis_basis_points = v.xccy_basis_basis_points;
    r.xccy_basis_source = v.xccy_basis_source.value_or("");
    r.description = v.description.value_or("");
    r.fixed_leg_payment_frequency_code = v.fixed_leg_payment_frequency_code;
    r.source_name = v.source_name;
    r.folder_id = v.folder_id;
    r.asset_class_code = v.asset_class_code;
    r.arrival_mode = v.arrival_mode;
    r.branching_ratio = v.branching_ratio;
    r.decay = v.decay;
    r.sensitivity = v.sensitivity;
    r.modified_by = v.modified_by;
    r.performed_by = v.performed_by;
    r.change_reason_code = v.change_reason_code;
    r.change_commentary = v.change_commentary;
    r.recorded_at = v.valid_from;

    ORES_LOG_SEV(lg(), trace) << "Mapped db entity. Result: " << r;
    return r;
}

ir_curve_generation_config_entity
ir_curve_generation_config_mapper::map(const domain::ir_curve_generation_config& v) {
    ORES_LOG_SEV(lg(), trace) << "Mapping domain entity: " << v;

    ir_curve_generation_config_entity r;
    r.id = v.id;
    r.tenant_id = v.tenant_id;
    r.version = v.version;
    r.party_id = v.party_id;
    r.config_id = v.config_id;
    r.currency_code = v.currency_code;
    r.index_family = v.index_family;
    r.tenor = v.tenor;
    r.role = v.role;
    r.process_type = v.process_type;
    r.ticks_per_hour = v.ticks_per_hour;
    r.enabled = v.enabled;
    r.auto_start = v.auto_start;
    r.price_source = v.price_source;
    r.rate_source = v.rate_source;
    r.derived_spread_basis_points = v.derived_spread_basis_points;
    r.derived_spread_source =
        v.derived_spread_source.empty() ? std::nullopt : std::optional(v.derived_spread_source);
    r.xccy_basis_basis_points = v.xccy_basis_basis_points;
    r.xccy_basis_source =
        v.xccy_basis_source.empty() ? std::nullopt : std::optional(v.xccy_basis_source);
    r.description = v.description.empty() ? std::nullopt : std::optional(v.description);
    r.fixed_leg_payment_frequency_code = v.fixed_leg_payment_frequency_code;
    r.source_name = v.source_name;
    r.folder_id = v.folder_id;
    r.asset_class_code = v.asset_class_code;
    r.arrival_mode = v.arrival_mode;
    r.branching_ratio = v.branching_ratio;
    r.decay = v.decay;
    r.sensitivity = v.sensitivity;
    r.modified_by = v.modified_by;
    r.performed_by = v.performed_by;
    r.change_reason_code = v.change_reason_code;
    r.change_commentary = v.change_commentary;

    ORES_LOG_SEV(lg(), trace) << "Mapped domain entity. Result: " << r;
    return r;
}

std::vector<domain::ir_curve_generation_config>
ir_curve_generation_config_mapper::map(const std::vector<ir_curve_generation_config_entity>& v) {
    return map_vector<ir_curve_generation_config_entity, domain::ir_curve_generation_config>(
        v, [](const auto& ve) { return map(ve); }, lg(), "db entities");
}

std::vector<ir_curve_generation_config_entity>
ir_curve_generation_config_mapper::map(const std::vector<domain::ir_curve_generation_config>& v) {
    return map_vector<domain::ir_curve_generation_config, ir_curve_generation_config_entity>(
        v, [](const auto& ve) { return map(ve); }, lg(), "domain entities");
}

}
