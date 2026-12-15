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
#ifndef ORES_MARKETDATA_CORE_SERVICE_FIXING_FALLBACK_HPP
#define ORES_MARKETDATA_CORE_SERVICE_FIXING_FALLBACK_HPP

#include "ores.marketdata.core/export.hpp"
#include "ores.ore.core/market/fixing.hpp"
#include <chrono>
#include <string>
#include <vector>

namespace ores::marketdata::service {

/**
 * @brief How far a fallback fixing may lag the day it fills, in calendar days.
 *
 * A week spans a weekend and a holiday break with a late feed; a feed silent for longer still
 * fails the trades that read it, so a dead feed is not hidden.
 */
inline constexpr int fixing_fallback_lag_days = 7;

/**
 * @brief The fills one index received: how many, and the first and last day filled.
 */
struct fixing_fallback_fill final {
    std::string index_name;
    int count = 0;
    std::chrono::year_month_day first;
    std::chrono::year_month_day last;
};

/**
 * @brief Fills the gaps in each index's fixings with the last fixing before them.
 *
 * An overnight index publishes on the next business day and the feeds deliver later still, so
 * a run often lacks a past fixing a coupon needs. Each weekday from a year before
 * @p valuation_date up to the day before it that has no fixing takes the value of the latest
 * fixing before it, when that fixing is at most @p lag_days older. A fixing before the first
 * one is never invented. The fills are appended to @p fixings and stated per index.
 *
 * This is the fallback ORE's enrichIndexFixings states, done before ORE reads the file: in
 * ORE 1.8.17 and 1.8.18 that parameter runs before the fixings are loaded and fills nothing.
 * The function goes when a released ORE carries the fix: OpenSourceRisk/Engine issue 390,
 * pull request 391. ORE's fill also takes the next fixing within ignoreFixingLead when no
 * earlier one is within the lag, so after the switch such a gap prices where it failed here.
 *
 * A filled weekday may be a holiday of the index; ORE reads a fixing only on a fixing date of
 * the index, so such a fill is never read. No generated coupon accrues over more than a year,
 * which bounds the days examined.
 */
ORES_MARKETDATA_CORE_EXPORT std::vector<fixing_fallback_fill>
fill_fixing_gaps(std::vector<ores::ore::market::fixing>& fixings,
                 std::chrono::year_month_day valuation_date,
                 int lag_days = fixing_fallback_lag_days);

}

#endif
