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
#ifndef ORES_REPORTING_CORE_REPOSITORY_REPORT_INSTANCE_ENTITY_HPP
#define ORES_REPORTING_CORE_REPOSITORY_REPORT_INSTANCE_ENTITY_HPP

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
 * @brief Represents a report instance in the database.
 *
 * Each member holds the type its column has, so the layer binds and reads it
 * in the binary format and the mapper copies it to the domain member. A column
 * whose type the layer has no codec for keeps its text, and the mapper converts
 * it.
 */
struct report_instance_entity {
    constexpr static const char* schema = "public";
    constexpr static const char* tablename = "ores_reporting_report_instances_tbl";

    boost::uuids::uuid id;
    utility::uuid::tenant_id tenant_id = utility::uuid::tenant_id::system();
    int version = 0;

    std::string name;

    std::string description;
    boost::uuids::uuid party_id;
    boost::uuids::uuid definition_id;
    std::string kind = "production";
    std::optional<boost::uuids::uuid> run_grant_id;
    std::optional<boost::uuids::uuid> fsm_state_id;
    boost::uuids::uuid trigger_id;
    std::string output_message;
    std::optional<std::string> output_storage_key;
    std::optional<db_timestamp> started_at;
    std::optional<db_timestamp> completed_at;
    std::optional<db_timestamp> priced_at;
    std::optional<std::string> price_note;
    std::optional<boost::uuids::uuid> engine_settings_id;
    std::optional<int> engine_settings_version;
    std::optional<boost::uuids::uuid> cut_id;
    std::optional<std::string> cut_label;
    std::optional<std::string> cut_kind_code;
    std::optional<db_timestamp> cut_timepoint;
    std::optional<boost::uuids::uuid> app_version_id;
    std::optional<std::string> device;
    std::optional<boost::uuids::uuid> parent_instance_id;
    std::optional<std::string> member_role;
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
        using e = report_instance_entity;
        namespace query_builder = ores::database::query_builder;
        return query_builder::columns<e>() | query_builder::key("id", &e::id) |
               query_builder::bind("tenant_id", &e::tenant_id) |
               query_builder::bind("version", &e::version) | query_builder::bind("name", &e::name) |
               query_builder::bind("description", &e::description) |
               query_builder::bind("party_id", &e::party_id) |
               query_builder::bind("definition_id", &e::definition_id) |
               query_builder::bind("kind", &e::kind) |
               query_builder::bind("run_grant_id", &e::run_grant_id) |
               query_builder::bind("fsm_state_id", &e::fsm_state_id) |
               query_builder::bind("trigger_id", &e::trigger_id) |
               query_builder::bind("output_message", &e::output_message) |
               query_builder::bind("output_storage_key", &e::output_storage_key) |
               query_builder::bind("started_at", &e::started_at) |
               query_builder::bind("completed_at", &e::completed_at) |
               query_builder::bind("priced_at", &e::priced_at) |
               query_builder::bind("price_note", &e::price_note) |
               query_builder::bind("engine_settings_id", &e::engine_settings_id) |
               query_builder::bind("engine_settings_version", &e::engine_settings_version) |
               query_builder::bind("cut_id", &e::cut_id) |
               query_builder::bind("cut_label", &e::cut_label) |
               query_builder::bind("cut_kind_code", &e::cut_kind_code) |
               query_builder::bind("cut_timepoint", &e::cut_timepoint) |
               query_builder::bind("app_version_id", &e::app_version_id) |
               query_builder::bind("device", &e::device) |
               query_builder::bind("parent_instance_id", &e::parent_instance_id) |
               query_builder::bind("member_role", &e::member_role) |
               query_builder::bind("modified_by", &e::modified_by) |
               query_builder::bind("performed_by", &e::performed_by) |
               query_builder::bind("change_reason_code", &e::change_reason_code) |
               query_builder::bind("change_commentary", &e::change_commentary) |
               query_builder::bind("valid_from", &e::valid_from) |
               query_builder::bind("valid_to", &e::valid_to);
    }
};

ORES_REPORTING_CORE_EXPORT std::ostream& operator<<(std::ostream& s,
                                                    const report_instance_entity& v);

}

#endif
