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
#include "ores.marketdata.service/app/published_surface_reader.hpp"
#include "ores.database/query_builder/execute.hpp"
#include "ores.logging/logger.hpp"
#include "ores.marketdata.service/app/published_curve_reader.hpp"
#include "ores.marketdata.service/app/published_surface_shapes.hpp"
#include "ores.marketdata.service/app/set_withdrawal.hpp"
#include "ores.platform/time/datetime.hpp"
#include "ores.refdata.core/repository/party_repository.hpp"
#include <boost/uuid/uuid_io.hpp>
#include <algorithm>
#include <map>
#include <stdexcept>

namespace ores::marketdata::service::app {

using namespace ores::logging;
using ores::platform::time::datetime;

/**
 * @brief The read's own helpers.
 *
 * They live in a named namespace and not an anonymous one: the service's route
 * units build into one translation unit, and a column index or a state name in
 * an anonymous namespace collides with its neighbours'.
 */
namespace published_surfaces {

[[nodiscard]] auto& published_surface_reader_lg() {
    static auto instance = make_logger("ores.marketdata.service.published_surface_reader");
    return instance;
}

using row = std::vector<std::optional<std::string>>;

constexpr std::size_t col_publish_id = 0;
constexpr std::size_t col_request_id = 1;
constexpr std::size_t col_publication_id = 2;
constexpr std::size_t col_party_id = 3;
constexpr std::size_t col_blueprint_id = 4;
constexpr std::size_t col_blueprint_name = 5;
constexpr std::size_t col_base_currency = 6;
constexpr std::size_t col_quote_currency = 7;
constexpr std::size_t col_smile_model = 8;
constexpr std::size_t col_series_id = 9;
constexpr std::size_t col_series_uri = 10;
constexpr std::size_t col_calibration_id = 11;
constexpr std::size_t col_calibration_version = 12;
constexpr std::size_t col_converged = 13;
constexpr std::size_t col_max_abs_error = 14;
constexpr std::size_t col_pillars_beyond_tolerance = 15;
constexpr std::size_t col_violation_count = 16;
constexpr std::size_t col_as_of = 17;
constexpr std::size_t col_published_by = 18;
constexpr std::size_t col_published_at = 19;
constexpr std::size_t col_superseded_at = 20;
constexpr std::size_t col_superseded_by_request = 21;
constexpr std::size_t col_superseded_as_of = 22;
constexpr std::size_t col_change_reason = 23;

/**
 * @brief The publish record's facts, with the blueprint and its series joined.
 *
 * The blueprint is joined because a surface's name is the blueprint's: a
 * publish record carries no name of its own, and a row that named nothing but
 * an id would be a row a person cannot choose.
 */
constexpr const char* surface_columns =
    " sp.id::text, sp.request_id::text, coalesce(sp.publication_id::text, ''),"
    " sp.party_id::text, sp.blueprint_id::text, coalesce(b.name, ''),"
    " coalesce(b.base_currency_code, ''), coalesce(b.quote_currency_code, ''),"
    " coalesce(b.smile_model, ''), sp.output_series_id::text, coalesce(s.oresmd_uri, ''),"
    " sp.calibration_id::text, sp.calibration_version::text, sp.converged::text,"
    " sp.max_abs_error::text, sp.pillars_beyond_tolerance::text, sp.violation_count::text,"
    " sp.as_of::text, sp.published_by, sp.published_at::text, sp.superseded_at::text,"
    " coalesce(sp.superseded_by_request_id::text, ''), sp.superseded_as_of::text,"
    " sp.change_reason_code";

constexpr const char* surface_from = " from ores_marketdata_fx_vol_surface_publishes_tbl sp"
                                     " left join ores_refdata_fx_vol_surface_blueprints_tbl b"
                                     "   on b.tenant_id = sp.tenant_id"
                                     "  and b.id = sp.blueprint_id"
                                     "  and b.valid_to = ores_utility_infinity_timestamp_fn()"
                                     " left join ores_marketdata_market_series_tbl s"
                                     "   on s.tenant_id = sp.tenant_id"
                                     "  and s.id = sp.output_series_id"
                                     "  and s.valid_to = ores_utility_infinity_timestamp_fn()";

std::string text_at(const row& r, std::size_t column) {
    if (column >= r.size() || !r[column])
        return {};
    return *r[column];
}

std::optional<std::chrono::system_clock::time_point> instant_at(const row& r, std::size_t column) {
    const auto value = text_at(r, column);
    if (value.empty())
        return std::nullopt;
    return datetime::from_db_string(value);
}

std::chrono::system_clock::time_point required_instant_at(const row& r, std::size_t column) {
    const auto value = instant_at(r, column);
    if (!value)
        throw std::runtime_error("the store holds no instant where one is required");
    return *value;
}

std::uint32_t count_at(const row& r, std::size_t column) {
    const auto value = text_at(r, column);
    return value.empty() ? 0U : static_cast<std::uint32_t>(std::stoul(value));
}

bool flag_at(const row& r, std::size_t column) {
    return text_at(r, column) == "t" || text_at(r, column) == "true";
}

double number_at(const row& r, std::size_t column) {
    const auto value = text_at(r, column);
    return value.empty() ? 0.0 : std::stod(value);
}

/**
 * @brief The state the record's own facts name.
 *
 * A surface ends by being superseded or by being withdrawn: a successor's
 * publish writes the instant and the request that replaced it, and a withdrawal
 * writes a new version whose reason says it left use. The state is read from
 * those facts rather than stored beside them, so the two cannot disagree.
 */
std::string state_of(const row& r) {
    if (instant_at(r, col_superseded_at))
        return "superseded";
    if (text_at(r, col_change_reason) == withdrawal_reason_of(set_kind::surface))
        return "withdrawn";
    if (instant_at(r, col_published_at))
        return "published";
    return "candidate";
}

messaging::published_fx_vol_surface surface_of(const row& r) {
    messaging::published_fx_vol_surface surface;
    surface.publish_id = text_at(r, col_publish_id);
    surface.request_id = text_at(r, col_request_id);
    surface.publication_id = text_at(r, col_publication_id);
    surface.party_id = text_at(r, col_party_id);
    surface.blueprint_id = text_at(r, col_blueprint_id);
    surface.blueprint_name = text_at(r, col_blueprint_name);
    surface.base_currency_code = text_at(r, col_base_currency);
    surface.quote_currency_code = text_at(r, col_quote_currency);
    surface.smile_model = text_at(r, col_smile_model);
    surface.output_series_id = text_at(r, col_series_id);
    surface.series_uri = text_at(r, col_series_uri);
    surface.calibration_id = text_at(r, col_calibration_id);
    surface.calibration_version = count_at(r, col_calibration_version);
    surface.converged = flag_at(r, col_converged);
    surface.max_abs_error = number_at(r, col_max_abs_error);
    surface.pillars_beyond_tolerance = count_at(r, col_pillars_beyond_tolerance);
    surface.violation_count = count_at(r, col_violation_count);
    surface.as_of = required_instant_at(r, col_as_of);
    surface.published_by = text_at(r, col_published_by);
    surface.published_at = required_instant_at(r, col_published_at);
    surface.state_code = state_of(r);
    surface.superseded_at = instant_at(r, col_superseded_at);
    surface.superseded_by_request_id = text_at(r, col_superseded_by_request);
    surface.superseded_as_of = instant_at(r, col_superseded_as_of);
    return surface;
}

/**
 * @brief Names each party the surfaces belong to, by its short code.
 *
 * The rows are read once for the whole page rather than once per surface,
 * because a page holds as many surfaces as the screen draws.
 */
void name_parties(const ores::database::context& ctx,
                  std::vector<messaging::published_fx_vol_surface>& surfaces) {
    std::vector<std::string> ids;
    for (const auto& surface : surfaces)
        if (!surface.party_id.empty() &&
            std::find(ids.begin(), ids.end(), surface.party_id) == ids.end())
            ids.push_back(surface.party_id);

    std::map<std::string, std::string> code_of;
    if (!ids.empty()) {
        ores::refdata::repository::party_repository repo;
        for (const auto& party : repo.read_latest(ctx, ids))
            code_of.emplace(boost::uuids::to_string(party.id), party.short_code);
    }

    for (auto& surface : surfaces) {
        const auto found = code_of.find(surface.party_id);
        if (found != code_of.end())
            surface.party = found->second;
    }
}

}

messaging::list_published_fx_vol_surfaces_response
list_published_fx_vol_surfaces(const ores::database::context& ctx,
                               const messaging::list_published_fx_vol_surfaces_request& request) {
    messaging::list_published_fx_vol_surfaces_response response;

    const auto tenant = ctx.tenant_id().to_string();
    // A parameter that is absent binds as SQL NULL: an empty text cannot be read
    // as a uuid, and the statement compares the parameter with is null.
    const std::optional<std::string> party =
        request.party_id.empty() ? std::nullopt : std::optional{request.party_id};
    const std::optional<std::string> publication =
        request.publication_id.empty() ? std::nullopt : std::optional{request.publication_id};

    const auto filter = " where sp.tenant_id = $1::uuid"
                        "   and sp.valid_to = ores_utility_infinity_timestamp_fn()"
                        "   and ($2::uuid is null or sp.party_id = $2::uuid)"
                        "   and ($3 = '' or coalesce(b.name, '') ilike '%' || $3 || '%')"
                        "   and ($4::boolean or sp.superseded_at is null)"
                        "   and ($5::uuid is null or sp.publication_id = $5::uuid)"
                        "   and (cardinality($6::uuid[]) = 0 or sp.id = any($6::uuid[]))";
    const std::vector<std::optional<std::string>> filter_params{
        tenant,
        party,
        request.search,
        request.include_ended ? "true" : "false",
        publication,
        id_array_of(request.publish_id_one_of)};

    // The set in use comes first and the superseded sets follow it, each newest
    // first, so a set nobody can price from never stands above the live one.
    const auto page_sql =
        std::string("select") + published_surfaces::surface_columns +
        published_surfaces::surface_from + filter +
        " order by (sp.superseded_at is not null), sp.published_at desc nulls last,"
        " sp.as_of desc, coalesce(b.name, '')"
        " offset $7::bigint limit $8::bigint";
    auto page_params = filter_params;
    page_params.push_back(std::to_string(request.offset));
    page_params.push_back(std::to_string(std::max(1U, request.limit)));

    const auto rows = ores::database::query_builder::execute_parameterized_multi_column_query(
        ctx,
        page_sql,
        page_params,
        published_surfaces::published_surface_reader_lg(),
        "Reading the published surfaces");

    std::vector<messaging::published_fx_vol_surface> surfaces;
    surfaces.reserve(rows.size());
    for (const auto& r : rows)
        surfaces.push_back(published_surfaces::surface_of(r));
    published_surfaces::name_parties(ctx, surfaces);
    std::vector<std::string> publish_ids;
    publish_ids.reserve(surfaces.size());
    for (const auto& one : surfaces)
        publish_ids.push_back(one.publish_id);
    for (auto& [publish_id, values] :
         read_surface_shapes(ctx,
                             "ores_marketdata_fx_vol_surface_publishes_tbl",
                             shape_axis::expiry_at_the_money,
                             publish_ids))
        response.shapes.push_back({.publish_id = publish_id, .values = std::move(values)});
    response.surfaces = std::move(surfaces);

    // The total is the whole filtered set and not the page, so a screen pages
    // without a second read of its own.
    const auto count_sql =
        std::string("select count(*)::text") + published_surfaces::surface_from + filter;
    const auto counted = ores::database::query_builder::execute_parameterized_multi_column_query(
        ctx,
        count_sql,
        filter_params,
        published_surfaces::published_surface_reader_lg(),
        "Counting the published surfaces");
    response.total = counted.empty() ? 0U : published_surfaces::count_at(counted.front(), 0);

    response.success = true;
    ORES_LOG_SEV(published_surfaces::published_surface_reader_lg(), debug)
        << "Read " << response.surfaces.size() << " published surface(s) of " << response.total;
    return response;
}

}
