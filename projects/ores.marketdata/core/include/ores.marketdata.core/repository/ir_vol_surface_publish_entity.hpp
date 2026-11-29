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
#ifndef ORES_MARKETDATA_CORE_REPOSITORY_IR_VOL_SURFACE_PUBLISH_ENTITY_HPP
#define ORES_MARKETDATA_CORE_REPOSITORY_IR_VOL_SURFACE_PUBLISH_ENTITY_HPP

#include "ores.database/query_builder/columns.hpp"
#include "ores.database/repository/db_types.hpp"
#include "ores.marketdata.core/export.hpp"
#include "ores.utility/uuid/tenant_id.hpp"
#include <boost/uuid/uuid.hpp>
#include <chrono>
#include <optional>
#include <ostream>
#include <string>

namespace ores::marketdata::repository {

using db_timestamp = ores::database::repository::db_timestamp;

/**
 * @brief Represents a ir vol surface publish in the database.
 *
 * Each member holds the type its column has, so the layer binds and reads it
 * in the binary format and the mapper copies it to the domain member. A column
 * whose type the layer has no codec for keeps its text, and the mapper converts
 * it.
 */
struct ir_vol_surface_publish_entity {
    constexpr static const char* schema = "public";
    constexpr static const char* tablename = "ores_marketdata_ir_vol_surface_publishes_tbl";

    boost::uuids::uuid id;
    utility::uuid::tenant_id tenant_id = utility::uuid::tenant_id::system();
    int version = 0;
    boost::uuids::uuid request_id;

    boost::uuids::uuid blueprint_id;

    boost::uuids::uuid party_id;
    db_timestamp as_of;
    boost::uuids::uuid output_series_id;
    boost::uuids::uuid calibration_id;
    int calibration_version = 0;
    double max_cell_error{};
    int cells_beyond_tolerance = 0;
    int violation_count = 0;
    int missing_cell_count = 0;
    std::optional<boost::uuids::uuid> publication_id;
    std::string published_by = "";
    std::optional<db_timestamp> published_at;
    std::optional<db_timestamp> superseded_at;
    std::optional<boost::uuids::uuid> superseded_by_request_id;
    std::optional<db_timestamp> superseded_as_of;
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
        using e = ir_vol_surface_publish_entity;
        namespace query_builder = ores::database::query_builder;
        return query_builder::columns<e>() | query_builder::key("id", &e::id) |
               query_builder::bind("tenant_id", &e::tenant_id) |
               query_builder::bind("version", &e::version) |
               query_builder::bind("request_id", &e::request_id) |
               query_builder::bind("blueprint_id", &e::blueprint_id) |
               query_builder::bind("party_id", &e::party_id) |
               query_builder::bind("as_of", &e::as_of) |
               query_builder::bind("output_series_id", &e::output_series_id) |
               query_builder::bind("calibration_id", &e::calibration_id) |
               query_builder::bind("calibration_version", &e::calibration_version) |
               query_builder::bind("max_cell_error", &e::max_cell_error) |
               query_builder::bind("cells_beyond_tolerance", &e::cells_beyond_tolerance) |
               query_builder::bind("violation_count", &e::violation_count) |
               query_builder::bind("missing_cell_count", &e::missing_cell_count) |
               query_builder::bind("publication_id", &e::publication_id) |
               query_builder::bind("published_by", &e::published_by) |
               query_builder::bind("published_at", &e::published_at) |
               query_builder::bind("superseded_at", &e::superseded_at) |
               query_builder::bind("superseded_by_request_id", &e::superseded_by_request_id) |
               query_builder::bind("superseded_as_of", &e::superseded_as_of) |
               query_builder::bind("modified_by", &e::modified_by) |
               query_builder::bind("performed_by", &e::performed_by) |
               query_builder::bind("change_reason_code", &e::change_reason_code) |
               query_builder::bind("change_commentary", &e::change_commentary) |
               query_builder::bind("valid_from", &e::valid_from) |
               query_builder::bind("valid_to", &e::valid_to);
    }
};

ORES_MARKETDATA_CORE_EXPORT std::ostream& operator<<(std::ostream& s,
                                                     const ir_vol_surface_publish_entity& v);

}

#endif
