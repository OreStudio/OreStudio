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
#include "ores.marketdata.service/app/party_fixing_list.hpp"
#include "ores.database/domain/context.hpp"
#include "ores.database/query_builder/execute.hpp"
#include "ores.logging/logger.hpp"
#include "ores.platform/time/datetime.hpp"
#include <boost/uuid/string_generator.hpp>
#include <boost/uuid/uuid_io.hpp>
#include <algorithm>
#include <cstddef>
#include <exception>
#include <optional>
#include <string>
#include <string_view>
#include <utility>
#include <vector>

namespace ores::marketdata::service::app {

namespace {

auto& party_fixing_list_lg() {
    static auto instance =
        ores::logging::make_logger("ores.marketdata.service.app.party_fixing_list");
    return instance;
}

/// The list's own columns and helpers, named apart from the other units that
/// build into one translation unit with it.
namespace party_list {

/// The columns the read states, so a row is read whole or not at all.
constexpr std::size_t k_request_id = 0;
constexpr std::size_t k_party_id = 1;
constexpr std::size_t k_uri = 2;
constexpr std::size_t k_fixing_date = 3;
constexpr std::size_t k_value = 4;
constexpr std::size_t k_reason_code = 5;
constexpr std::size_t k_explanation = 6;
constexpr std::size_t k_stated_by = 7;
constexpr std::size_t k_stated_at = 8;
constexpr std::size_t k_state = 9;
constexpr std::size_t k_authorised_at = 10;
constexpr std::size_t k_withdrawal_request_id = 11;
constexpr std::size_t k_withdrawal_state = 12;
constexpr std::size_t k_platform_value = 13;
constexpr std::size_t k_auto_approval_code = 14;
constexpr std::size_t k_platform_reason = 15;
constexpr std::size_t k_columns = 16;

std::string text_of(const std::optional<std::string>& value) {
    return value.value_or(std::string{});
}

/// The asset class an address names: the part between the scheme and the next slash.
std::string asset_class_of(std::string_view uri) {
    constexpr std::string_view scheme = "oresmd://";
    if (!uri.starts_with(scheme))
        return {};
    const auto host = uri.substr(scheme.size());
    return std::string(host.substr(0, host.find('/')));
}

/// The list's columns, in the order every read of a fixing states them.
constexpr std::string_view fixing_columns =
    "request_id::text, party_id::text, oresmd_uri, fixing_date::text, value,"
    " reason_code, explanation, stated_by, stated_at::text, state,"
    " authorised_at::text, withdrawal_request_id::text, withdrawal_state, platform_value,"
    " auto_approval_code, platform_reason";

/// One fixing, read from the list's columns at the head of a row.
::ores::marketdata::messaging::party_fixing_state
fixing_of(const std::vector<std::optional<std::string>>& row) {
    using ores::platform::time::datetime;
    ::ores::marketdata::messaging::party_fixing_state fixing;
    fixing.request_id = text_of(row[k_request_id]);
    fixing.party_id = text_of(row[k_party_id]);
    fixing.oresmd_uri = text_of(row[k_uri]);
    fixing.asset_class = asset_class_of(fixing.oresmd_uri);
    fixing.fixing_date = datetime::from_iso8601_date(text_of(row[k_fixing_date]));
    fixing.value = text_of(row[k_value]);
    fixing.reason_code = text_of(row[k_reason_code]);
    fixing.explanation = text_of(row[k_explanation]);
    fixing.stated_by = text_of(row[k_stated_by]);
    fixing.stated_at = datetime::from_db_string(text_of(row[k_stated_at]));
    fixing.state = text_of(row[k_state]);
    if (row[k_authorised_at])
        fixing.authorised_at = datetime::from_db_string(*row[k_authorised_at]);
    fixing.withdrawal.request_id = text_of(row[k_withdrawal_request_id]);
    fixing.withdrawal.state = text_of(row[k_withdrawal_state]);
    fixing.platform_value = text_of(row[k_platform_value]);
    fixing.auto_approval_code = text_of(row[k_auto_approval_code]);
    fixing.platform_reason = text_of(row[k_platform_reason]);
    return fixing;
}

/// Whether the text is a class a caller may name: lower-case letters and underscores.
bool is_class(std::string_view text) {
    return std::ranges::all_of(text, [](char c) { return (c >= 'a' && c <= 'z') || c == '_'; });
}

}

}

::ores::marketdata::messaging::list_party_fixing_states_response list_party_fixing_states(
    const ores::database::context& ctx,
    const ::ores::marketdata::messaging::list_party_fixing_states_request& request) {
    using namespace party_list;
    ::ores::marketdata::messaging::list_party_fixing_states_response resp;

    std::optional<boost::uuids::uuid> party = ctx.party_id();
    if (!request.party_id.empty()) {
        try {
            party = boost::uuids::string_generator{}(request.party_id);
        } catch (const std::exception&) {
            resp.message = "No party has the id " + request.party_id + ".";
            return resp;
        }
    }
    if (!party) {
        resp.message = "Name the party whose fixings to list, because this session works in none.";
        return resp;
    }
    if (!is_class(request.asset_class)) {
        resp.message = "Name the asset class as the address names it, such as fx or ir.";
        return resp;
    }

    const auto rows = ores::database::query_builder::execute_parameterized_multi_column_query(
        ctx,
        "select " + std::string(fixing_columns) +
            "  from ores_marketdata_party_fixings_fn($1::uuid, $2::uuid)"
            " where $3::text = ''"
            " or split_part(substr(oresmd_uri, length('oresmd://') + 1), '/', 1) = $3::text",
        {ctx.tenant_id().to_string(), boost::uuids::to_string(*party), request.asset_class},
        party_fixing_list_lg(),
        "Listing the fixings a party stated");

    resp.fixings.reserve(rows.size());
    for (const auto& row : rows) {
        if (row.size() < k_columns)
            continue;
        resp.fixings.push_back(fixing_of(row));
    }
    resp.success = true;
    return resp;
}

::ores::marketdata::messaging::list_party_fixing_subjects_response list_party_fixing_subjects(
    const ores::database::context& ctx,
    const ::ores::marketdata::messaging::list_party_fixing_subjects_request& request) {
    using namespace party_list;
    ::ores::marketdata::messaging::list_party_fixing_subjects_response resp;

    // An id that is not one names no request, so it is left out of the read
    // rather than refused: the page it came from still has its other rows.
    std::string ids = "{";
    for (const auto& id : request.request_ids) {
        try {
            const auto parsed = boost::uuids::string_generator{}(id);
            if (ids.size() > 1)
                ids += ',';
            ids += boost::uuids::to_string(parsed);
        } catch (const std::exception&) {
            continue;
        }
    }
    ids += '}';
    resp.success = true;
    if (ids.size() == 2)
        return resp;

    constexpr std::size_t columns = k_columns + 6;
    const auto rows = ores::database::query_builder::execute_parameterized_multi_column_query(
        ctx,
        "select " + std::string(fixing_columns) +
            ", asked_request_id::text, party_name, reads_value, reads_source,"
            " withdrawal_reason_code, withdrawal_explanation"
            "  from ores_marketdata_party_fixing_subjects_fn($1::uuid, $2::uuid[])",
        {ctx.tenant_id().to_string(), ids},
        party_fixing_list_lg(),
        "Reading the fixing each approval request is about");

    resp.subjects.reserve(rows.size());
    for (const auto& row : rows) {
        if (row.size() < columns)
            continue;
        std::size_t at = k_columns;
        const auto next = [&] {
            return text_of(row[at++]);
        };
        ::ores::marketdata::messaging::party_fixing_subject subject;
        subject.fixing = party_list::fixing_of(row);
        subject.request_id = next();
        subject.party_name = next();
        subject.reads_value = next();
        subject.reads_source = next();
        subject.withdrawal_reason_code = next();
        subject.withdrawal_explanation = next();
        resp.subjects.push_back(std::move(subject));
    }
    return resp;
}

}
