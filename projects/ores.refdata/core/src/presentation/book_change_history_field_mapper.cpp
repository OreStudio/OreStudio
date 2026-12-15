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
 * Template: cpp_history_field_mapper.cpp.mustache
 * To modify, update the template and regenerate.
 */
#include "ores.refdata.core/presentation/book_change_history_field_mapper.hpp"
#include "ores.diff/domain/field_value.hpp"
#include "ores.history.api/domain/provenance_fields.hpp"
#include "ores.platform/time/datetime.hpp"
#include "ores.refdata.api/domain/book_change.hpp"
#include <boost/uuid/uuid_io.hpp>
#include <string>
#include <vector>

namespace ores::refdata::presentation {

std::vector<ores::diff::domain::field_value>
render_book_change_fields(const domain::book_change& v) {
    using ores::diff::domain::field_value;
    std::vector<field_value> fields;

    fields.push_back({.name = "ID", .value = boost::uuids::to_string(v.id)});
    fields.push_back({.name = "Request ID", .value = boost::uuids::to_string(v.request_id)});
    fields.push_back({.name = "Line No", .value = std::to_string(v.line_no)});
    fields.push_back({.name = "Operation", .value = v.operation});
    fields.push_back({.name = "Base Version", .value = std::to_string(v.base_version)});
    fields.push_back({.name = "Applied", .value = v.applied ? "true" : "false"});
    fields.push_back({.name = "Entity ID", .value = boost::uuids::to_string(v.entity_id)});
    fields.push_back({.name = "Party ID", .value = boost::uuids::to_string(v.party_id)});
    fields.push_back({.name = "Name", .value = v.name});
    fields.push_back({.name = "Description", .value = v.description});
    fields.push_back(
        {.name = "Parent Portfolio ID", .value = boost::uuids::to_string(v.parent_portfolio_id)});
    fields.push_back(
        {.name = "Owner Unit ID",
         .value = v.owner_unit_id ? boost::uuids::to_string(*v.owner_unit_id) : std::string{}});
    fields.push_back({.name = "Functional Currency", .value = v.functional_currency});
    fields.push_back({.name = "Gl Account Ref", .value = v.gl_account_ref});
    fields.push_back({.name = "Cost Center", .value = v.cost_center});
    fields.push_back({.name = "Book Status", .value = v.book_status});
    fields.push_back({.name = "Regulatory Book Type", .value = v.regulatory_book_type});
    fields.push_back({.name = "Book Purpose Type", .value = v.book_purpose_type});
    fields.push_back({.name = "Ledger Feed Type", .value = v.ledger_feed_type});
    fields.push_back({.name = "Valuation Route", .value = v.valuation_route});
    fields.push_back({.name = "Is Sweepable", .value = v.is_sweepable ? "true" : "false"});
    fields.push_back(
        {.name = "Restricts Product Types", .value = v.restricts_product_types ? "true" : "false"});
    fields.push_back({.name = "Rates Centre Code", .value = v.rates_centre_code});
    fields.push_back(
        {.name = "Sandbox ID",
         .value = v.sandbox_id ? boost::uuids::to_string(*v.sandbox_id) : std::string{}});
    using ores::history::domain::provenance_fields;
    fields.push_back({.name = provenance_fields::modified_by, .value = v.modified_by});
    fields.push_back({.name = provenance_fields::performed_by, .value = v.performed_by});
    fields.push_back(
        {.name = provenance_fields::change_reason_code, .value = v.change_reason_code});
    fields.push_back({.name = provenance_fields::change_commentary, .value = v.change_commentary});
    fields.push_back({.name = provenance_fields::recorded_at,
                      .value = ores::platform::time::datetime::to_iso8601_utc(v.recorded_at)});

    return fields;
}

}
