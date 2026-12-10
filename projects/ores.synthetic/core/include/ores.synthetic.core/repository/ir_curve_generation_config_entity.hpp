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
#ifndef ORES_SYNTHETIC_CORE_REPOSITORY_IR_CURVE_GENERATION_CONFIG_ENTITY_HPP
#define ORES_SYNTHETIC_CORE_REPOSITORY_IR_CURVE_GENERATION_CONFIG_ENTITY_HPP

#include "ores.database/query_builder/columns.hpp"
#include "ores.database/repository/db_types.hpp"
#include "ores.synthetic.core/export.hpp"
#include "ores.utility/uuid/tenant_id.hpp"
#include <boost/uuid/uuid.hpp>
#include <chrono>
#include <optional>
#include <ostream>
#include <string>

namespace ores::synthetic::repository {

using db_timestamp = ores::database::repository::db_timestamp;

/**
 * @brief Represents a ir curve generation config in the database.
 *
 * Each member holds the type its column has, so the layer binds and reads it
 * in the binary format and the mapper copies it to the domain member. A column
 * whose type the layer has no codec for keeps its text, and the mapper converts
 * it.
 */
struct ir_curve_generation_config_entity {
    constexpr static const char* schema = "public";
    constexpr static const char* tablename = "ores_synthetic_ir_curve_generation_configs_tbl";

    boost::uuids::uuid id;
    utility::uuid::tenant_id tenant_id = utility::uuid::tenant_id::system();
    int version = 0;
    boost::uuids::uuid party_id;

    boost::uuids::uuid config_id;


    std::string currency_code;


    std::string index_family;


    std::string tenor;


    std::string role = "self_discounting";

    std::string process_type = "VASICEK";
    int ticks_per_hour = 0;
    bool enabled = false;
    bool auto_start = false;
    std::string price_source = "fixed";
    std::string rate_source = "process";
    double derived_spread_basis_points = 0.0;
    std::optional<std::string> derived_spread_source;
    double xccy_basis_basis_points = 0.0;
    std::optional<std::string> xccy_basis_source;
    std::optional<std::string> description;
    std::string fixed_leg_payment_frequency_code = "Annual";
    std::string source_name;
    std::optional<boost::uuids::uuid> folder_id;
    std::string asset_class_code = "interest_rates";
    std::string arrival_mode = "periodic";
    double branching_ratio = 0.0;
    double decay = 1.0;
    double sensitivity = 1.0;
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
        using e = ir_curve_generation_config_entity;
        namespace query_builder = ores::database::query_builder;
        return query_builder::columns<e>() | query_builder::key("id", &e::id) |
               query_builder::bind("tenant_id", &e::tenant_id) |
               query_builder::bind("version", &e::version) |
               query_builder::bind("party_id", &e::party_id) |
               query_builder::bind("config_id", &e::config_id) |
               query_builder::bind("currency_code", &e::currency_code) |
               query_builder::bind("index_family", &e::index_family) |
               query_builder::bind("tenor", &e::tenor) | query_builder::bind("role", &e::role) |
               query_builder::bind("process_type", &e::process_type) |
               query_builder::bind("ticks_per_hour", &e::ticks_per_hour) |
               query_builder::bind("enabled", &e::enabled) |
               query_builder::bind("auto_start", &e::auto_start) |
               query_builder::bind("price_source", &e::price_source) |
               query_builder::bind("rate_source", &e::rate_source) |
               query_builder::bind("derived_spread_basis_points", &e::derived_spread_basis_points) |
               query_builder::bind("derived_spread_source", &e::derived_spread_source) |
               query_builder::bind("xccy_basis_basis_points", &e::xccy_basis_basis_points) |
               query_builder::bind("xccy_basis_source", &e::xccy_basis_source) |
               query_builder::bind("description", &e::description) |
               query_builder::bind("fixed_leg_payment_frequency_code",
                                   &e::fixed_leg_payment_frequency_code) |
               query_builder::bind("source_name", &e::source_name) |
               query_builder::bind("folder_id", &e::folder_id) |
               query_builder::bind("asset_class_code", &e::asset_class_code) |
               query_builder::bind("arrival_mode", &e::arrival_mode) |
               query_builder::bind("branching_ratio", &e::branching_ratio) |
               query_builder::bind("decay", &e::decay) |
               query_builder::bind("sensitivity", &e::sensitivity) |
               query_builder::bind("modified_by", &e::modified_by) |
               query_builder::bind("performed_by", &e::performed_by) |
               query_builder::bind("change_reason_code", &e::change_reason_code) |
               query_builder::bind("change_commentary", &e::change_commentary) |
               query_builder::bind("valid_from", &e::valid_from) |
               query_builder::bind("valid_to", &e::valid_to);
    }
};

ORES_SYNTHETIC_CORE_EXPORT std::ostream& operator<<(std::ostream& s,
                                                    const ir_curve_generation_config_entity& v);

}

#endif
