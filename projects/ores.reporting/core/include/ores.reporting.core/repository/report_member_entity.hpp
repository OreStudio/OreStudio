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
#ifndef ORES_REPORTING_CORE_REPOSITORY_REPORT_MEMBER_ENTITY_HPP
#define ORES_REPORTING_CORE_REPOSITORY_REPORT_MEMBER_ENTITY_HPP

#include "ores.database/query_builder/columns.hpp"
#include "ores.database/repository/db_types.hpp"
#include "ores.reporting.core/export.hpp"
#include "ores.utility/uuid/tenant_id.hpp"
#include <boost/uuid/uuid.hpp>
#include <chrono>
#include <optional>
#include <ostream>
#include <string>

namespace ores::reporting::repository {

using db_timestamp = ores::database::repository::db_timestamp;

/**
 * @brief Represents a report member in the database.
 *
 * Junction table with composite primary key (composite_definition_id, member_definition_id,
 * valid_from).
 */
struct report_member_entity {
    constexpr static const char* schema = "public";
    constexpr static const char* tablename = "ores_reporting_report_members_tbl";

    boost::uuids::uuid composite_definition_id;

    std::string tenant_id;
    boost::uuids::uuid member_definition_id;

    int version = 0;

    std::string member_role;


    std::string mode;


    int maximum_age_seconds{};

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
        using e = report_member_entity;
        namespace query_builder = ores::database::query_builder;
        return query_builder::columns<e>() |
               query_builder::key("composite_definition_id", &e::composite_definition_id) |
               query_builder::bind_text("tenant_id", &e::tenant_id) |
               query_builder::bind("member_definition_id", &e::member_definition_id) |
               query_builder::bind("version", &e::version) |
               query_builder::bind("member_role", &e::member_role) |
               query_builder::bind("mode", &e::mode) |
               query_builder::bind("maximum_age_seconds", &e::maximum_age_seconds) |
               query_builder::bind("modified_by", &e::modified_by) |
               query_builder::bind("performed_by", &e::performed_by) |
               query_builder::bind("change_reason_code", &e::change_reason_code) |
               query_builder::bind("change_commentary", &e::change_commentary) |
               query_builder::bind("valid_from", &e::valid_from) |
               query_builder::bind("valid_to", &e::valid_to);
    }
};

ORES_REPORTING_CORE_EXPORT std::ostream& operator<<(std::ostream& s, const report_member_entity& v);

}

#endif
