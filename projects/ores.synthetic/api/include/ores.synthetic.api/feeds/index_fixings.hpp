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
#ifndef ORES_SYNTHETIC_API_FEEDS_INDEX_FIXINGS_HPP
#define ORES_SYNTHETIC_API_FEEDS_INDEX_FIXINGS_HPP

#include "ores.synthetic.api/domain/ir_curve_generation_config.hpp"
#include "ores.synthetic.api/export.hpp"
#include <chrono>
#include <cstdint>
#include <expected>
#include <set>
#include <string>
#include <vector>

namespace ores::synthetic::feed {

/**
 * @brief One day of an index's fixing history.
 */
struct index_fixing final {
    std::chrono::year_month_day date;
    /// The rate as decimal text, which is the form the store keeps.
    std::string value;

    friend bool operator==(const index_fixing&, const index_fixing&) = default;
};

/**
 * @brief The oresmd address of the series an index's fixings are published into.
 *
 * An interest rate curve of @p index_family in @p currency at @p tenor states the
 * index of that name: =libor= in GBP at 3M is
 * =oresmd://ir/GBP?type=fixing&index=ibor&name=LIBOR&tenor=3M=. An overnight family
 * has no tenor, so its curve leaves @p tenor empty and its address states none.
 *
 * The address is written by the codec the market reads, so a series a feed creates
 * and a series a trade requires are one text, and not two spellings of one index.
 * The pgTAP test synthetic_curve_fixing_addresses_test.sql builds the same address
 * in SQL to check every curve against the conventions; change both together.
 *
 * @return The address, or why the index has none: an empty currency or family, or
 * an index ORE's own name grammar does not read back.
 */
ORES_SYNTHETIC_API_EXPORT std::expected<std::string, std::string> index_fixing_uri(
    const std::string& currency, const std::string& index_family, const std::string& tenor);

/**
 * @brief The address of the fixings a curve states for its own index.
 *
 * A curve states the fixings of the index of its family and tenor. The
 * meeting-dated variant of an overnight curve, tenor =FOMC=, is a shape of one
 * curve's short end and not an index of its own, so it states none: the
 * standard curve of the family states them.
 *
 * @return The address, or why the curve states no fixings.
 */
ORES_SYNTHETIC_API_EXPORT std::expected<std::string, std::string>
curve_fixing_uri(const domain::ir_curve_generation_config& curve);

/**
 * @brief Whether a history's days move by an amount of the level or by a proportion of it.
 *
 * A rate moves by an amount: a 5 basis point day moves a 5% rate and a 0.5% rate alike,
 * and a rate may fall below zero. A price moves by a proportion of itself, so an FX
 * fixing near 150 and one near 1.2 move alike in percent, and a price stays positive.
 */
enum class fixing_walk_kind : std::uint8_t { by_amount, by_proportion };

/**
 * @brief How a history's days move away from the level the input states.
 *
 * The daily spread is in the walk's own unit: a rate for a walk by amount, a log return
 * for one by proportion. The reversion pulls each day back towards the level, which is
 * what keeps a long history from wandering. A walk has no default: the input's kind
 * decides which one applies, so a caller states it.
 */
struct fixing_walk final {
    fixing_walk_kind kind;
    double daily_spread;
    double reversion;
};

/**
 * @brief The walk of a rate fixing: 5 basis points a day by amount.
 *
 * About 80 basis points a year, the order of the realised normal volatility of the US
 * Treasury par yields from two years out over 2016 to 2026 (63 to 113 basis points a year;
 * see the evidence of the interest rate surface story). The reversion keeps a history of
 * two years within a band of a few hundred basis points of the level.
 */
inline constexpr fixing_walk rate_fixing_walk{
    .kind = fixing_walk_kind::by_amount, .daily_spread = 0.0005, .reversion = 0.01};

/**
 * @brief The walk of a price fixing, such as an FX cut: 0.5% a day by proportion.
 *
 * About 8% a year, the order of the realised volatility of the major currency pairs.
 */
inline constexpr fixing_walk price_fixing_walk{
    .kind = fixing_walk_kind::by_proportion, .daily_spread = 0.005, .reversion = 0.01};

/**
 * @brief The fixings of an index for the business days ending on @p as_of.
 *
 * The days run from @p as_of back over @p days business days, Monday to Friday. No
 * calendar is read: a fixing on a day a market is shut is a value no leg resets on,
 * because a leg's schedule skips the day, and a publisher that fixes a currency has
 * no calendar the market data store can name.
 *
 * The walk starts at @p level, the value the input states for this index at the
 * as-of, and every day's value is the walk's value at that day, added to the level for a
 * walk by amount and multiplying it for one by proportion. The walk is shifted
 * so that the last day, which is @p as_of, is exactly @p level: the history and the
 * curve therefore agree on the day the run starts.
 *
 * The draws come from the run's seed and the index's address, so two runs with one
 * seed state the same history, and a restart republishes the same values. A day in
 * @p held is left out, which is how a value the store already holds, such as a
 * public fixing, is never stated again.
 *
 * @param level The index's value at @p as_of, as its input states it.
 * @param as_of The business day the history ends on.
 * @param days How many business days the history covers, counting @p as_of.
 * @param run_seed The run's seed.
 * @param index_uri The index's oresmd address, which keys the draws.
 * @param held The days the series already holds.
 * @param walk The kind, the spread and the reversion of the walk.
 *
 * @return The fixings, oldest first, or why none was stated: a level that is not a
 * finite number, a price that is not positive, or a walk whose spread or reversion is
 * negative.
 */
ORES_SYNTHETIC_API_EXPORT std::expected<std::vector<index_fixing>, std::string>
derive_fixing_history(double level,
                      std::chrono::year_month_day as_of,
                      int days,
                      std::uint64_t run_seed,
                      const std::string& index_uri,
                      const std::set<std::chrono::year_month_day>& held,
                      fixing_walk walk);

}

#endif
