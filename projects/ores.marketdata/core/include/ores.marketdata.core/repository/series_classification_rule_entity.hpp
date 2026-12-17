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
#ifndef ORES_MARKETDATA_CORE_REPOSITORY_SERIES_CLASSIFICATION_RULE_ENTITY_HPP
#define ORES_MARKETDATA_CORE_REPOSITORY_SERIES_CLASSIFICATION_RULE_ENTITY_HPP

#include "ores.database/query_builder/columns.hpp"
#include "ores.database/repository/db_types.hpp"
#include "ores.marketdata.core/export.hpp"
#include "ores.utility/uuid/tenant_id.hpp"
#include <chrono>
#include <optional>
#include <ostream>
#include <string>

namespace ores::marketdata::repository {

using db_timestamp = ores::database::repository::db_timestamp;

/**
 * @brief Represents a series classification rule in the database.
 *
 * Each member holds the type its column has, so the layer binds and reads it
 * in the binary format and the mapper copies it to the domain member. A column
 * whose type the layer has no codec for keeps its text, and the mapper converts
 * it.
 */
// compass:except(wide_types/over_ceiling) expires=2027-05-18 approver=marco reason=the rule names the identity instrument and quote and kind and assigns the asset class and the subclass and the measure in the same row beside the description that says why it reads that way and the audit tail
struct series_classification_rule_entity {
    constexpr static const char* schema = "public";
    constexpr static const char* tablename = "ores_marketdata_series_classification_rules_tbl";

    std::string instrument;
    std::string quote;
    std::string key_kind;
    utility::uuid::tenant_id tenant_id = utility::uuid::tenant_id::system();
    int version = 0;
    std::string asset_class_source;
    std::optional<std::string> asset_class_code;
    std::string series_subclass_code;
    std::string probability_measure_code;
    std::string description;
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
        using e = series_classification_rule_entity;
        namespace query_builder = ores::database::query_builder;
        return query_builder::columns<e>() | query_builder::key("instrument", &e::instrument) |
               query_builder::key("quote", &e::quote) |
               query_builder::key("key_kind", &e::key_kind) |
               query_builder::bind("tenant_id", &e::tenant_id) |
               query_builder::bind("version", &e::version) |
               query_builder::bind("asset_class_source", &e::asset_class_source) |
               query_builder::bind("asset_class_code", &e::asset_class_code) |
               query_builder::bind("series_subclass_code", &e::series_subclass_code) |
               query_builder::bind("probability_measure_code", &e::probability_measure_code) |
               query_builder::bind("description", &e::description) |
               query_builder::bind("modified_by", &e::modified_by) |
               query_builder::bind("performed_by", &e::performed_by) |
               query_builder::bind("change_reason_code", &e::change_reason_code) |
               query_builder::bind("change_commentary", &e::change_commentary) |
               query_builder::bind("valid_from", &e::valid_from) |
               query_builder::bind("valid_to", &e::valid_to);
    }
};

ORES_MARKETDATA_CORE_EXPORT std::ostream& operator<<(std::ostream& s,
                                                     const series_classification_rule_entity& v);

}

#endif
