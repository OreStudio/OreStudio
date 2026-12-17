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
#include "fx_spot_reader.hpp"
#include "curve_pillar_reader.hpp"
#include "ores.marketdata.core/repository/market_observation_repository.hpp"
#include "ores.marketdata.core/repository/market_series_repository.hpp"
#include "ores.marketdata.core/repository/provider_repository.hpp"
#include <boost/uuid/uuid_io.hpp>
#include <map>
#include <vector>

namespace ores::marketdata::service {

std::optional<spot_reading> find_spot(const ores::database::context& ctx,
                                      const fx_pair_codes& pair,
                                      std::chrono::system_clock::time_point as_of,
                                      const std::optional<boost::uuids::uuid>& party_id) {
    const auto uri =
        "oresmd://fx/" + pair.base + "?type=series&instrument=fx_spot&quote=rate&ccy=" + pair.quote;
    repository::market_series_repository series_repo;
    repository::market_observation_repository observation_repo;

    std::map<std::string, int> ranks;
    for (const auto& provider : repository::provider_repository{}.read_latest(ctx))
        ranks.emplace(provider.code, provider.precedence);

    std::vector<spot_source> sources;
    std::vector<std::optional<domain::market_observation>> latest;
    for (const auto& series : series_repo.read_latest_by_uri(ctx, uri)) {
        if (party_id && series.party_id != *party_id)
            continue;
        std::optional<domain::market_observation> newest;
        for (auto& observation : observation_repo.read_as_of(ctx, series.id, as_of))
            if (!newest || observation.observation_datetime > newest->observation_datetime)
                newest = std::move(observation);
        const auto rank = ranks.find(series.provider_code);
        sources.push_back(
            {.provider_code = series.provider_code,
             .precedence = rank == ranks.end() ? 1000 : rank->second,
             .latest = newest ? std::optional(newest->observation_datetime) : std::nullopt});
        latest.push_back(std::move(newest));
    }
    const auto chosen = preferred_spot_source(sources);
    if (!chosen)
        return std::nullopt;
    const auto& observation = *latest[*chosen];
    return spot_reading{observation_value(observation),
                        observation.observation_datetime,
                        boost::uuids::to_string(observation.series_id)};
}

}
