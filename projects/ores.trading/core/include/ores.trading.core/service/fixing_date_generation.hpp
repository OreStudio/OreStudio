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
#ifndef ORES_TRADING_CORE_SERVICE_FIXING_DATE_GENERATION_HPP
#define ORES_TRADING_CORE_SERVICE_FIXING_DATE_GENERATION_HPP

#include "ores.analytics.quant/domain/business_day_mask.hpp"
#include "ores.trading.api/domain/swap_leg.hpp"
#include "ores.trading.core/export.hpp"
#include "ores.trading.core/service/business_day_port.hpp"
#include "ores.trading.core/service/index_convention_port.hpp"
#include "ores.trading.core/service/period_date_generation.hpp"
#include "ores.trading.core/service/schedule_rule_mapping.hpp"
#include <chrono>
#include <cstddef>
#include <span>
#include <string_view>
#include <vector>

namespace ores::trading::service {

/**
 * @brief The fixing dates of a batch of floating legs, as flat columns.
 *
 * One entry of @c source, @c horizon and @c ends per leg derived, in the
 * order of the period schedules. Leg @c i owns the dates from @c ends[i-1]
 * to @c ends[i].
 */
struct generated_fixing_dates final {
    /// For each leg derived, which of the generated period schedules it is.
    std::vector<std::size_t> source;
    /// For each leg derived, the horizon of the fixing calendar it read.
    std::vector<ores::analytics::quant::domain::date_horizon> horizon;
    /// For each leg derived, the codes of the fixing calendars it read.
    std::vector<std::vector<std::string>> calendar_codes;
    std::vector<std::chrono::sys_days> dates;
    std::vector<std::size_t> ends;
    /// The floating legs that have no fixing dates, and why. @c row is the
    /// generated period schedule of the leg.
    std::vector<schedule_rule_refusal> refusals;
};

/**
 * @brief Derives the fixing dates of floating legs from their period dates,
 * in one pass of the quant component's @c derive_fixing_dates.
 *
 * @p legs holds one entry per generated schedule of @p periods: the leg the
 * schedule belongs to, or null for a schedule that needs no fixing dates. A
 * leg must name a floating index.
 *
 * The rule of a leg comes from the leg and from the convention of its index,
 * which @p indexes answers once for the batch:
 * - A term index fixes once per period. The lag is the fixing days the leg
 *   states, or those of the index. The leg fixes in arrears when it says so.
 *   With a lag of zero the reference date moves to the preceding business
 *   day, which is the default of QuantLib.
 * - An overnight index fixes on each business day of the period, moved by
 *   the following convention, with no lag. The fixing days of the leg are
 *   not read.
 * - The fixing calendar is the one the leg states, or that of the index.
 *   @p calendars answers the calendars once for the batch.
 *
 * A leg with no dates is named in @c refusals and the others are still
 * derived. A leg is refused when its index has no convention, when its lag
 * is negative or longer than the engine takes, when it states no fixing
 * calendar and its index states none, when its calendar has no answer, when
 * it is an overnight leg that states a lookback or a rate cutoff, and when
 * the engine refuses it. The engine refuses with a @c std::logic_error; each
 * leg is then derived alone, so that the refusal falls on the leg that
 * caused it. Any other exception is a fault and leaves this function.
 *
 * @throws std::invalid_argument if @p legs and the schedules of @p periods
 * differ in number.
 */
[[nodiscard]] ORES_TRADING_CORE_EXPORT generated_fixing_dates
generate_fixing_dates(const generated_period_dates& periods,
                      std::span<const domain::swap_leg* const> legs,
                      const index_convention_port& indexes,
                      const business_day_port& calendars,
                      std::string_view actor_token);

} // namespace ores::trading::service

#endif
