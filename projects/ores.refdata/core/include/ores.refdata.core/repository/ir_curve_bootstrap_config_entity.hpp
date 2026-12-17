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
 * Template: cpp_domain_type_entity.hpp.mustache
 * To modify, update the template and regenerate.
 */
#ifndef ORES_REFDATA_CORE_REPOSITORY_IR_CURVE_BOOTSTRAP_CONFIG_ENTITY_HPP
#define ORES_REFDATA_CORE_REPOSITORY_IR_CURVE_BOOTSTRAP_CONFIG_ENTITY_HPP

#include "ores.database/query_builder/columns.hpp"
#include "ores.database/repository/db_types.hpp"
#include "ores.refdata.core/export.hpp"
#include "ores.utility/uuid/tenant_id.hpp"
#include <boost/uuid/uuid.hpp>
#include <chrono>
#include <optional>
#include <ostream>
#include <string>

namespace ores::refdata::repository {

using db_timestamp = ores::database::repository::db_timestamp;

/**
 * @brief Represents a ir curve bootstrap config in the database.
 *
 * Each member holds the type its column has, so the layer binds and reads it
 * in the binary format and the mapper copies it to the domain member. A column
 * whose type the layer has no codec for keeps its text, and the mapper converts
 * it.
 */
struct ir_curve_bootstrap_config_entity {
    constexpr static const char* schema = "public";
    constexpr static const char* tablename = "ores_refdata_ir_curve_bootstrap_configs_tbl";

    boost::uuids::uuid id;
    utility::uuid::tenant_id tenant_id = utility::uuid::tenant_id::system();
    int version = 0;
    boost::uuids::uuid output_series_id;

    boost::uuids::uuid party_id;
    std::string name;
    std::string currency_code;
    std::string index_tenor;
    std::string curve_family_role = "FUNDING";
    std::string funding_basis_code;
    std::optional<boost::uuids::uuid> discount_curve_config_id;
    std::optional<boost::uuids::uuid> foreign_anchor_config_id;
    std::optional<boost::uuids::uuid> index_curve_config_id;
    std::string interpolation_method = "LOG_LINEAR_DISCOUNT";
    std::string day_count_convention;
    std::string tenor_convention_code;
    std::string split_tenor_code;
    std::string modified_by;
    std::string performed_by;
    std::string change_reason_code;
    std::string change_commentary;
    db_timestamp valid_from = db_timestamp::max();
    db_timestamp valid_to = db_timestamp::max();

    /**
     * @brief The columns of the table, named as the members, with the key.
     */
    static constexpr auto columns() {
        using e = ir_curve_bootstrap_config_entity;
        namespace query_builder = ores::database::query_builder;
        return query_builder::columns<e>() | query_builder::key("id", &e::id) |
               query_builder::bind("tenant_id", &e::tenant_id) |
               query_builder::bind("version", &e::version) |
               query_builder::bind("output_series_id", &e::output_series_id) |
               query_builder::bind("party_id", &e::party_id) |
               query_builder::bind("name", &e::name) |
               query_builder::bind("currency_code", &e::currency_code) |
               query_builder::bind("index_tenor", &e::index_tenor) |
               query_builder::bind("curve_family_role", &e::curve_family_role) |
               query_builder::bind("funding_basis_code", &e::funding_basis_code) |
               query_builder::bind("discount_curve_config_id", &e::discount_curve_config_id) |
               query_builder::bind("foreign_anchor_config_id", &e::foreign_anchor_config_id) |
               query_builder::bind("index_curve_config_id", &e::index_curve_config_id) |
               query_builder::bind("interpolation_method", &e::interpolation_method) |
               query_builder::bind("day_count_convention", &e::day_count_convention) |
               query_builder::bind("tenor_convention_code", &e::tenor_convention_code) |
               query_builder::bind("split_tenor_code", &e::split_tenor_code) |
               query_builder::bind("modified_by", &e::modified_by) |
               query_builder::bind("performed_by", &e::performed_by) |
               query_builder::bind("change_reason_code", &e::change_reason_code) |
               query_builder::bind("change_commentary", &e::change_commentary) |
               query_builder::bind("valid_from", &e::valid_from) |
               query_builder::bind("valid_to", &e::valid_to);
    }
};

ORES_REFDATA_CORE_EXPORT std::ostream& operator<<(std::ostream& s,
                                                  const ir_curve_bootstrap_config_entity& v);

}

#endif
