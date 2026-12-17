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
#include "ores.marketdata.core/repository/manual_fixing_guard.hpp"
#include "ores.logging/logger.hpp"
#include "ores.marketdata.core/repository/observation_lineage_repository.hpp"
#include <algorithm>
#include <chrono>
#include <set>
#include <string>
#include <utility>

namespace ores::marketdata::repository {

using namespace ores::logging;

namespace {

auto& fixing_guard_lg() {
    static auto instance = make_logger("ores.marketdata.repository.manual_fixing_guard");
    return instance;
}

/// The day an annex row names: its instant floored to the day it falls on.
std::chrono::year_month_day day_of(std::chrono::system_clock::time_point instant) {
    return std::chrono::year_month_day{std::chrono::floor<std::chrono::days>(instant)};
}

}

std::vector<domain::market_fixing>
manual_fixing_guard::unstated(const ores::database::context& ctx,
                              const boost::uuids::uuid& series_id,
                              std::vector<domain::market_fixing> rows) {
    if (rows.empty())
        return rows;

    std::set<std::chrono::year_month_day> stated;
    for (const auto& annex :
         observation_lineage_repository{}.read_manual_for_series(ctx, series_id))
        stated.insert(day_of(annex.observation_datetime));
    if (stated.empty())
        return rows;

    const auto before = rows.size();
    std::erase_if(rows, [&stated](const auto& row) { return stated.contains(row.fixing_date); });
    if (rows.size() != before)
        ORES_LOG_SEV(fixing_guard_lg(), info) << "Dropped " << before - rows.size() << " of "
                                              << before << " fixings for days a party stated.";
    return rows;
}

}
