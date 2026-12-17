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
#ifndef ORES_SYNTHETIC_CORE_REPOSITORY_TRADE_GENERATION_CONFIG_ENTITY_HPP
#define ORES_SYNTHETIC_CORE_REPOSITORY_TRADE_GENERATION_CONFIG_ENTITY_HPP

#include "ores.database/query_builder/columns.hpp"
#include "ores.database/repository/db_types.hpp"
#include "ores.synthetic.core/export.hpp"
#include "ores.utility/decimal/decimal.hpp"
#include "ores.utility/uuid/tenant_id.hpp"
#include <boost/uuid/uuid.hpp>
#include <chrono>
#include <optional>
#include <ostream>
#include <string>

namespace ores::synthetic::repository {

using db_timestamp = ores::database::repository::db_timestamp;

/**
 * @brief Represents a trade generation config in the database.
 *
 * Each member holds the type its column has, so the layer binds and reads it
 * in the binary format and the mapper copies it to the domain member. A column
 * whose type the layer has no codec for keeps its text, and the mapper converts
 * it.
 */
struct trade_generation_config_entity {
    constexpr static const char* schema = "public";
    constexpr static const char* tablename = "ores_synthetic_trade_generation_configs_tbl";

    boost::uuids::uuid id;
    utility::uuid::tenant_id tenant_id = utility::uuid::tenant_id::system();
    int version = 0;
    boost::uuids::uuid party_id;


    std::string name;

    std::string description;
    std::string asset_class_code = "interest_rates";
    std::string min_tenor_code;
    std::string max_tenor_code;
    ores::utility::decimal::decimal min_notional;
    ores::utility::decimal::decimal max_notional;
    std::chrono::year_month_day as_of_date;
    std::uint64_t seed = 1;
    int trades_per_book = 8;
    int structures_per_book = 2;
    double ibor_share = 0.1;
    bool enabled = false;
    std::optional<std::string> reference_curve_id;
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
        using e = trade_generation_config_entity;
        namespace query_builder = ores::database::query_builder;
        return query_builder::columns<e>() | query_builder::key("id", &e::id) |
               query_builder::bind("tenant_id", &e::tenant_id) |
               query_builder::bind("version", &e::version) |
               query_builder::bind("party_id", &e::party_id) |
               query_builder::bind("name", &e::name) |
               query_builder::bind("description", &e::description) |
               query_builder::bind("asset_class_code", &e::asset_class_code) |
               query_builder::bind("min_tenor_code", &e::min_tenor_code) |
               query_builder::bind("max_tenor_code", &e::max_tenor_code) |
               query_builder::bind("min_notional", &e::min_notional) |
               query_builder::bind("max_notional", &e::max_notional) |
               query_builder::bind("as_of_date", &e::as_of_date) |
               query_builder::bind("seed", &e::seed) |
               query_builder::bind("trades_per_book", &e::trades_per_book) |
               query_builder::bind("structures_per_book", &e::structures_per_book) |
               query_builder::bind("ibor_share", &e::ibor_share) |
               query_builder::bind("enabled", &e::enabled) |
               query_builder::bind("reference_curve_id", &e::reference_curve_id) |
               query_builder::bind("modified_by", &e::modified_by) |
               query_builder::bind("performed_by", &e::performed_by) |
               query_builder::bind("change_reason_code", &e::change_reason_code) |
               query_builder::bind("change_commentary", &e::change_commentary) |
               query_builder::bind("valid_from", &e::valid_from) |
               query_builder::bind("valid_to", &e::valid_to);
    }
};

ORES_SYNTHETIC_CORE_EXPORT std::ostream& operator<<(std::ostream& s,
                                                    const trade_generation_config_entity& v);

}

#endif
