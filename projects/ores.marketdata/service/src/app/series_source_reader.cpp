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
#include "ores.marketdata.service/app/series_source_reader.hpp"
#include "ores.database/domain/context.hpp"
#include "ores.database/query_builder/execute.hpp"
#include "ores.logging/logger.hpp"
#include "ores.platform/time/datetime.hpp"
#include <optional>
#include <stdexcept>
#include <string>
#include <vector>

namespace ores::marketdata::service::app {

using namespace ores::logging;
using ores::platform::time::datetime;

namespace series_sources {

[[nodiscard]] auto& series_source_reader_lg() {
    static auto instance = make_logger("ores.marketdata.service.series_source_reader");
    return instance;
}

constexpr std::size_t col_series_id = 0;
constexpr std::size_t col_uri = 1;
constexpr std::size_t col_provider = 2;
constexpr std::size_t col_derivation = 3;
constexpr std::size_t col_points = 4;
constexpr std::size_t col_as_of = 5;
constexpr std::size_t column_count = 6;

/**
 * @brief The sources of the last set of points of a series.
 *
 * The series is named by its address: each party holds its own series of one
 * address, and the rows the caller may read decide whose lineage answers. The
 * sources of two parties that share an address and a provider are one line.
 * Each party's series answers with its own last set, so a party whose last
 * set is older than another's keeps its sources; a caller that sees one party
 * reads that party's count of points, and one that sees several reads their sum.
 */
constexpr const char* sources_sql =
    "with made as ("
    "  select l.observation_datetime, l.source_series_ids,"
    "   max(l.observation_datetime) over (partition by l.series_id) as series_latest"
    "  from ores_marketdata_observation_lineages_tbl l"
    "  join ores_marketdata_market_series_tbl d"
    "    on d.id = l.series_id and d.valid_to = ores_utility_infinity_timestamp_fn()"
    "  where l.tenant_id = $1::uuid and d.oresmd_uri = $2"
    "    and l.valid_to = ores_utility_infinity_timestamp_fn()),"
    " latest as (select max(observation_datetime) as at from made)"
    " select min(e.id), coalesce(s.oresmd_uri, ''), coalesce(s.provider_code, ''),"
    "  coalesce(s.derivation_kind, ''), count(*)::text, latest.at::text"
    " from made"
    " cross join latest"
    " cross join lateral jsonb_array_elements_text(made.source_series_ids) e(id)"
    " left join ores_marketdata_market_series_tbl s"
    "   on s.id = e.id::uuid and s.valid_to = ores_utility_infinity_timestamp_fn()"
    " where made.observation_datetime = made.series_latest"
    " group by coalesce(s.oresmd_uri, e.id), s.oresmd_uri, s.provider_code,"
    "  s.derivation_kind, latest.at"
    " order by coalesce(s.oresmd_uri, ''), coalesce(s.provider_code, '')";

}

messaging::list_series_sources_response
list_series_sources(const ores::database::context& ctx,
                    const messaging::list_series_sources_request& request) {
    if (request.oresmd_uri.empty())
        throw std::invalid_argument("The read of the sources of a series names no series.");

    messaging::list_series_sources_response response;
    const auto rows = ores::database::query_builder::execute_parameterized_multi_column_query(
        ctx,
        series_sources::sources_sql,
        {ctx.tenant_id().to_string(), request.oresmd_uri},
        series_sources::series_source_reader_lg(),
        "Reading the sources of a series");

    for (const auto& row : rows) {
        if (row.size() < series_sources::column_count || !row[series_sources::col_series_id])
            continue;
        messaging::series_source source;
        source.series_id = *row[series_sources::col_series_id];
        source.oresmd_uri = row[series_sources::col_uri].value_or("");
        source.provider_code = row[series_sources::col_provider].value_or("");
        source.derivation_kind = row[series_sources::col_derivation].value_or("");
        source.points =
            static_cast<std::uint32_t>(std::stoul(row[series_sources::col_points].value_or("0")));
        if (!response.as_of && row[series_sources::col_as_of] &&
            !row[series_sources::col_as_of]->empty())
            response.as_of = datetime::from_db_string(*row[series_sources::col_as_of]);
        response.sources.push_back(std::move(source));
    }

    response.success = true;
    ORES_LOG_SEV(series_sources::series_source_reader_lg(), debug)
        << "Read " << response.sources.size() << " source(s) of series " << request.oresmd_uri;
    return response;
}

}
