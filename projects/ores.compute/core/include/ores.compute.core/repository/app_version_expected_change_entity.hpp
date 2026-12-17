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
#ifndef ORES_COMPUTE_CORE_REPOSITORY_APP_VERSION_EXPECTED_CHANGE_ENTITY_HPP
#define ORES_COMPUTE_CORE_REPOSITORY_APP_VERSION_EXPECTED_CHANGE_ENTITY_HPP

#include "ores.compute.core/export.hpp"
#include "ores.database/query_builder/columns.hpp"
#include "ores.database/repository/db_types.hpp"
#include "ores.utility/uuid/tenant_id.hpp"
#include <boost/uuid/uuid.hpp>
#include <chrono>
#include <optional>
#include <ostream>
#include <string>

namespace ores::compute::repository {

using db_timestamp = ores::database::repository::db_timestamp;

/**
 * @brief Represents a app version expected change in the database.
 *
 * Each member holds the type its column has, so the layer binds and reads it
 * in the binary format and the mapper copies it to the domain member. A column
 * whose type the layer has no codec for keeps its text, and the mapper converts
 * it.
 */
// compass:except(wide_types/over_ceiling) expires=2027-06-17 approver=marco reason=the row is one change a release states, keyed by the app version and the family and measure and trade type it touches, with its kind and the bound on a move and the words of the release, beside the audit tail and the tenant that holds it
struct app_version_expected_change_entity {
    constexpr static const char* schema = "public";
    constexpr static const char* tablename = "ores_compute_app_version_expected_changes_tbl";

    boost::uuids::uuid id;
    utility::uuid::tenant_id tenant_id = utility::uuid::tenant_id::system();
    int version = 0;
    boost::uuids::uuid app_version_id;
    std::optional<std::string> family;
    std::optional<std::string> measure;
    std::optional<std::string> trade_type;
    std::string change_kind;
    std::optional<double> tolerance;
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
        using e = app_version_expected_change_entity;
        namespace query_builder = ores::database::query_builder;
        return query_builder::columns<e>() | query_builder::key("id", &e::id) |
               query_builder::bind("tenant_id", &e::tenant_id) |
               query_builder::bind("version", &e::version) |
               query_builder::bind("app_version_id", &e::app_version_id) |
               query_builder::bind("family", &e::family) |
               query_builder::bind("measure", &e::measure) |
               query_builder::bind("trade_type", &e::trade_type) |
               query_builder::bind("change_kind", &e::change_kind) |
               query_builder::bind("tolerance", &e::tolerance) |
               query_builder::bind("description", &e::description) |
               query_builder::bind("modified_by", &e::modified_by) |
               query_builder::bind("performed_by", &e::performed_by) |
               query_builder::bind("change_reason_code", &e::change_reason_code) |
               query_builder::bind("change_commentary", &e::change_commentary) |
               query_builder::bind("valid_from", &e::valid_from) |
               query_builder::bind("valid_to", &e::valid_to);
    }
};

ORES_COMPUTE_CORE_EXPORT std::ostream& operator<<(std::ostream& s,
                                                  const app_version_expected_change_entity& v);

}

#endif
