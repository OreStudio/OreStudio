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
#include "ores.marketdata.core/service/published_curve_set.hpp"
#include "ores.database/domain/context.hpp"
#include "ores.marketdata.core/repository/curve_publish_repository.hpp"
#include "ores.marketdata.core/repository/market_observation_repository.hpp"
#include <algorithm>

namespace ores::marketdata::service {

namespace {

/// The instant a stored timestamp holds, so a set's as-of and its points compare equal.
std::chrono::system_clock::time_point at_store_precision(std::chrono::system_clock::time_point t) {
    return std::chrono::floor<std::chrono::microseconds>(t);
}

}

std::optional<domain::curve_publish>
published_curve_set::select(std::span<const domain::curve_publish> sets,
                            std::chrono::system_clock::time_point as_of) {
    const domain::curve_publish* best = nullptr;
    for (const auto& set : sets) {
        if (!set.published_at || set.withdrawn_at || set.as_of > as_of)
            continue;
        if (!best || set.as_of > best->as_of ||
            (set.as_of == best->as_of && *set.published_at > *best->published_at))
            best = &set;
    }
    return best ? std::optional(*best) : std::nullopt;
}

bool published_curve_set::is_curve_output(const domain::market_series& series) {
    return series.derivation_kind == curve_bootstrap_kind;
}

std::optional<resolved_curve_set>
published_curve_set::read(const ores::database::context& ctx,
                          const boost::uuids::uuid& output_series_id,
                          std::chrono::system_clock::time_point as_of) {
    const auto sets =
        repository::curve_publish_repository{}.read_applied_for_series(ctx, output_series_id);
    auto set = select(sets, as_of);
    if (!set)
        return std::nullopt;
    auto points = points_of(ctx, *set);
    return resolved_curve_set{.set = std::move(*set), .points = std::move(points)};
}

std::vector<std::chrono::system_clock::time_point>
published_curve_set::published_as_ofs(const ores::database::context& ctx,
                                      const boost::uuids::uuid& output_series_id,
                                      std::chrono::system_clock::time_point from,
                                      std::chrono::system_clock::time_point to) {
    std::vector<std::chrono::system_clock::time_point> out;
    for (const auto& set :
         repository::curve_publish_repository{}.read_applied_for_series(ctx, output_series_id))
        if (!set.withdrawn_at && set.as_of >= from && set.as_of <= to)
            out.push_back(set.as_of);
    std::ranges::sort(out);
    out.erase(std::unique(out.begin(), out.end()), out.end());
    return out;
}

std::optional<std::vector<std::chrono::system_clock::time_point>>
published_curve_set::range_instants(
    const ores::database::context& ctx,
    const domain::market_series& series,
    std::chrono::system_clock::time_point from,
    std::chrono::system_clock::time_point to,
    const std::vector<std::chrono::system_clock::time_point>& stated) {
    if (!is_curve_output(series))
        return stated;
    // Named instants are the caller's whole request, so the range does not narrow them.
    using clock = std::chrono::system_clock;
    auto published =
        stated.empty() ?
            published_as_ofs(ctx, series.id, from, to) :
            published_as_ofs(ctx, series.id, clock::time_point::min(), clock::time_point::max());
    if (!stated.empty())
        std::erase_if(published, [&](const auto& at) {
            return std::ranges::none_of(stated, [&](const auto& s) {
                return at_store_precision(s) == at_store_precision(at);
            });
        });
    if (published.empty())
        return std::nullopt;
    return published;
}

bool published_curve_set::is_point_of(const domain::curve_publish& set,
                                      std::chrono::system_clock::time_point observed) {
    return at_store_precision(observed) == at_store_precision(set.as_of);
}

std::vector<domain::market_observation>
published_curve_set::points_of(const ores::database::context& ctx,
                               const domain::curve_publish& set) {
    // A read by as-of returns, per point, the newest observation at or before the
    // instant, which would include a candidate computed earlier for a point the
    // set no longer holds. The set is what was written at its own as-of.
    auto points = repository::market_observation_repository{}.read_as_of(
        ctx, set.output_series_id, set.as_of);
    std::erase_if(points, [&](const domain::market_observation& o) {
        return !is_point_of(set, o.observation_datetime);
    });
    return points;
}

}
