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
#include "ores.marketdata.core/service/series_snapshot_reader.hpp"
#include "ores.database/domain/context.hpp"
#include "ores.logging/logger.hpp"
#include "ores.marketdata.api/datum/oresmd_uri_codec.hpp"
#include "ores.marketdata.core/repository/curve_publish_repository.hpp"
#include "ores.marketdata.core/repository/curve_snapshot_staleness.hpp"
#include "ores.marketdata.core/repository/market_observation_repository.hpp"
#include "ores.marketdata.core/repository/market_series_identity_reader.hpp"
#include "ores.marketdata.core/repository/observation_lineage_repository.hpp"
#include "ores.marketdata.core/repository/tick_entitlement.hpp"
#include "ores.marketdata.core/service/published_curve_set.hpp"
#include "ores.marketdata.core/service/series_shape.hpp"
#include "ores.platform/time/datetime.hpp"
#include <boost/uuid/uuid_io.hpp>
#include <algorithm>
#include <chrono>
#include <cstddef>
#include <map>
#include <optional>
#include <stdexcept>
#include <string>
#include <string_view>
#include <utility>
#include <vector>

namespace ores::marketdata::service {

using namespace ores::logging;

namespace {

inline std::string_view series_snapshot_reader_logger_name =
    "ores.marketdata.core.series_snapshot_reader";

[[nodiscard]] auto& series_snapshot_reader_lg() {
    static auto instance = make_logger(series_snapshot_reader_logger_name);
    return instance;
}

/// A refusal the caller reads, rather than an outcome it must infer.
ores::marketdata::messaging::get_curve_snapshot_response
series_snapshot_reader_refuse(std::string why) {
    ores::marketdata::messaging::get_curve_snapshot_response response;
    response.success = false;
    response.message = std::move(why);
    return response;
}

/// Where each placed value came from, index for index with the grid. A point with
/// no annex row is quoted, and a node no point stands at is a hole.
std::vector<messaging::point_provenance>
read_provenance(const ores::database::context& ctx,
                const boost::uuids::uuid& series_id,
                const std::vector<repository::observation_record>& placed,
                const std::vector<std::size_t>& placed_nodes,
                std::size_t node_count) {
    std::vector<repository::observation_lineage_repository::point_key> keys;
    keys.reserve(placed.size());
    for (const auto& record : placed)
        keys.push_back({record.observation.observation_datetime, record.observation.oresmd_uri});
    const auto annexes =
        repository::observation_lineage_repository{}.read_latest_for_points(ctx, series_id, keys);

    std::map<std::pair<std::string, std::chrono::system_clock::time_point>,
             const domain::observation_lineage*>
        annex_of;
    for (const auto& annex : annexes)
        annex_of.emplace(std::pair{annex.oresmd_uri, annex.observation_datetime}, &annex);

    std::vector<messaging::point_provenance> result(node_count);
    for (std::size_t i = 0; i < placed.size(); ++i) {
        auto& entry = result[placed_nodes[i]];
        entry.source_kind = "quoted";
        const auto found = annex_of.find(
            {placed[i].observation.oresmd_uri, placed[i].observation.observation_datetime});
        if (found == annex_of.end())
            continue;
        const auto& annex = *found->second;
        entry.source_kind = annex.point_source_kind;
        entry.modified_by = annex.modified_by;
        entry.change_reason_code = annex.change_reason_code;
        entry.change_commentary = annex.change_commentary;
        entry.recorded_at = annex.recorded_at;
        if (annex.derivation_config_id) {
            entry.derivation_config_id = boost::uuids::to_string(*annex.derivation_config_id);
            entry.derivation_config_version = annex.derivation_config_version;
        }
        if (annex.source_as_of)
            entry.source_as_of = *annex.source_as_of;
    }
    return result;
}

}

ores::marketdata::messaging::get_curve_snapshot_response
series_snapshot_reader::read(const ores::database::context& ctx,
                             const ores::marketdata::messaging::get_curve_snapshot_request& request,
                             std::chrono::system_clock::time_point as_of) {
    using ores::marketdata::datum::name_of;

    // Set before the series is resolved, so an empty snapshot still carries the
    // instant it is relative to rather than leaving it at the epoch.
    ores::marketdata::messaging::get_curve_snapshot_response response;
    response.as_of = as_of;

    repository::market_series_identity_reader resolver;
    const auto series = resolver.read(ctx, request.series_identity);
    if (series.empty()) {
        // No series carries the identity, which is not an error: a feed may not
        // have published yet, and the answer is an empty snapshot.
        response.success = true;
        return response;
    }
    if (series.size() > 1)
        return series_snapshot_reader_refuse(
            "the identity names " + std::to_string(series.size()) +
            " series; state the party or the provider so that it names one");

    // The records below include ticks when the party may compute from them. A snapshot returns
    // the values to the party, so a derived right alone does not serve. A party with no right
    // reads only its own observation rows.
    if (const auto& provider = series.front().provider_code;
        ctx.party_id() && repository::may_compute_from_ticks(ctx, provider) &&
        !repository::may_read_ticks(ctx, provider))
        return series_snapshot_reader_refuse("the party holds no display or non-display right to "
                                             "provider " +
                                             provider);

    const auto series_id = boost::uuids::to_string(series.front().id);
    const auto declared = read_series_shape(ctx, series_id);
    if (declared.axes.empty())
        return series_snapshot_reader_refuse(
            "the object declares no axis, so it is not a composite object");

    const series_grid grid(declared);
    response.coordinate_fields.reserve(declared.axes.size());
    for (const auto axis : declared.axes)
        response.coordinate_fields.emplace_back(name_of(axis));
    response.nodes.reserve(grid.size());
    for (std::size_t n = 0; n < grid.size(); ++n)
        response.nodes.push_back({grid.coordinates(n), {}});
    response.values.assign(grid.size(), std::string());
    response.recorded_at.assign(grid.size(), std::chrono::system_clock::time_point{});

    // A curve's output series holds every candidate's points beside the published
    // sets, so its read takes the set the rule selects and the points at that set's
    // own as-of. Any other series is read at the instant asked.
    std::optional<domain::curve_publish> curve_set;
    if (published_curve_set::is_curve_output(series.front())) {
        curve_set = published_curve_set::select(
            repository::curve_publish_repository{}.read_applied_for_series(ctx, series.front().id),
            as_of);
        if (!curve_set)
            return series_snapshot_reader_refuse(
                "the curve has no published set at or before " +
                ores::platform::time::datetime::to_iso8601_utc(as_of));
    }
    auto records = repository::market_observation_repository{}.read_as_of_records(
        ctx, series.front().id, curve_set ? curve_set->as_of : as_of);
    if (curve_set) {
        const auto at = std::chrono::floor<std::chrono::microseconds>(curve_set->as_of);
        std::erase_if(records, [&](const repository::observation_record& r) {
            return std::chrono::floor<std::chrono::microseconds>(
                       r.observation.observation_datetime) != at;
        });
    }
    // The staleness is measured over the points the response shows, so the age
    // and the spread never include a point that has no node.
    std::vector<repository::observation_record> placed;
    std::vector<std::size_t> placed_nodes;
    placed.reserve(records.size());
    placed_nodes.reserve(records.size());
    // The read returns one record per distinct oresmd URI, and the URIs of one
    // series differ only in their coordinates, so no two records share a node.
    for (const auto& record : records) {
        const auto parsed = datum::oresmd_uri_codec::read(record.observation.oresmd_uri);
        if (!parsed)
            throw std::runtime_error("a stored oresmd URI does not read: " +
                                     record.observation.oresmd_uri);
        const auto node = grid.node_of(*parsed);
        if (!node)
            continue;
        response.values[*node] = record.observation.value;
        response.recorded_at[*node] = record.recorded_at;
        placed.push_back(record);
        placed_nodes.push_back(*node);
    }

    if (request.include_provenance)
        response.provenance =
            read_provenance(ctx, series.front().id, placed, placed_nodes, grid.size());

    const auto summary = repository::summarise_staleness(placed, as_of);
    response.oldest_age_seconds = summary.oldest_age_seconds;
    response.spread_seconds = summary.spread_seconds;
    response.warning = summary.warning;

    // The set the values are, so the points served and the set named are one.
    if (curve_set) {
        response.published_at = curve_set->published_at;
        response.published_by = curve_set->published_by;
        response.published_as_of = curve_set->as_of;
        response.approval_request_id = boost::uuids::to_string(curve_set->request_id);
    }

    ORES_LOG_SEV(series_snapshot_reader_lg(), debug)
        << "Read the snapshot of series " << series_id << ": " << placed.size() << " points over "
        << grid.size() << " nodes";
    response.success = true;
    return response;
}

}
