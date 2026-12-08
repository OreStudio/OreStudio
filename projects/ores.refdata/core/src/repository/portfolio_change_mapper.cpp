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
#include "ores.refdata.core/repository/portfolio_change_mapper.hpp"
#include "ores.database/repository/mapper_helpers.hpp"
#include "ores.refdata.api/domain/portfolio_change.hpp"
#include "ores.refdata.api/domain/portfolio_change_json_io.hpp" // IWYU pragma: keep.
#include "ores.refdata.core/repository/portfolio_change_entity.hpp"
#include <boost/lexical_cast.hpp>
#include <boost/uuid/uuid.hpp>
#include <boost/uuid/uuid_io.hpp>
#include <optional>
#include <vector>

namespace ores::refdata::repository {

using namespace ores::logging;
using namespace ores::database::repository;

domain::portfolio_change portfolio_change_mapper::map(const portfolio_change_entity& v) {
    ORES_LOG_SEV(lg(), trace) << "Mapping db entity: " << v;

    domain::portfolio_change r;
    r.version = v.version;
    r.tenant_id = v.tenant_id;
    r.id = v.id;
    r.request_id = v.request_id;
    r.line_no = v.line_no;
    r.operation = v.operation;
    r.base_version = v.base_version;
    r.applied = v.applied;
    r.entity_id = v.entity_id;
    r.party_id = v.party_id;
    r.name = v.name;
    r.description = v.description.value_or("");
    r.parent_portfolio_id = v.parent_portfolio_id;
    r.owner_unit_id = v.owner_unit_id;
    r.purpose_type = v.purpose_type;
    r.aggregation_ccy = v.aggregation_ccy.value_or("");
    r.is_virtual = v.is_virtual;
    r.sandbox_id = v.sandbox_id;
    r.status = v.status;
    r.modified_by = v.modified_by;
    r.performed_by = v.performed_by;
    r.change_reason_code = v.change_reason_code;
    r.change_commentary = v.change_commentary;
    r.recorded_at = v.valid_from;

    ORES_LOG_SEV(lg(), trace) << "Mapped db entity. Result: " << r;
    return r;
}

portfolio_change_entity portfolio_change_mapper::map(const domain::portfolio_change& v) {
    ORES_LOG_SEV(lg(), trace) << "Mapping domain entity: " << v;

    portfolio_change_entity r;
    r.id = v.id;
    r.tenant_id = v.tenant_id;
    r.version = v.version;
    r.request_id = v.request_id;
    r.line_no = v.line_no;
    r.operation = v.operation;
    r.base_version = v.base_version;
    r.applied = v.applied;
    r.entity_id = v.entity_id;
    r.party_id = v.party_id;
    r.name = v.name;
    r.description = v.description.empty() ? std::nullopt : std::optional(v.description);
    r.parent_portfolio_id = v.parent_portfolio_id;
    r.owner_unit_id = v.owner_unit_id;
    r.purpose_type = v.purpose_type;
    r.aggregation_ccy = v.aggregation_ccy.empty() ? std::nullopt : std::optional(v.aggregation_ccy);
    r.is_virtual = v.is_virtual;
    r.sandbox_id = v.sandbox_id;
    r.status = v.status;
    r.modified_by = v.modified_by;
    r.performed_by = v.performed_by;
    r.change_reason_code = v.change_reason_code;
    r.change_commentary = v.change_commentary;

    ORES_LOG_SEV(lg(), trace) << "Mapped domain entity. Result: " << r;
    return r;
}

std::vector<domain::portfolio_change>
portfolio_change_mapper::map(const std::vector<portfolio_change_entity>& v) {
    return map_vector<portfolio_change_entity, domain::portfolio_change>(
        v, [](const auto& ve) { return map(ve); }, lg(), "db entities");
}

std::vector<portfolio_change_entity>
portfolio_change_mapper::map(const std::vector<domain::portfolio_change>& v) {
    return map_vector<domain::portfolio_change, portfolio_change_entity>(
        v, [](const auto& ve) { return map(ve); }, lg(), "domain entities");
}

}
