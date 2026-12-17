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
#ifndef ORES_TRADING_CORE_SERVICE_PERIOD_DATE_GENERATION_HPP
#define ORES_TRADING_CORE_SERVICE_PERIOD_DATE_GENERATION_HPP

#include "ores.analytics.quant/domain/business_day_mask.hpp"
#include "ores.trading.api/domain/instrument_schedule.hpp"
#include "ores.trading.core/export.hpp"
#include "ores.trading.core/service/business_day_port.hpp"
#include "ores.trading.core/service/schedule_rule_mapping.hpp"
#include <chrono>
#include <cstddef>
#include <memory>
#include <span>
#include <string_view>
#include <vector>

namespace ores::trading::service {

/**
 * @brief The period dates of a batch of stated schedules, as flat columns.
 *
 * One entry of @c source, @c horizon and @c ends per schedule generated, in
 * the order the schedules were given. Schedule @c i owns the dates from
 * @c ends[i-1] to @c ends[i]. @c regular holds one flag per date: whether
 * the period that starts at the date is one tenor long. The flag of the last
 * date of a schedule starts no period and means nothing.
 */
struct generated_period_dates final {
    /// For each schedule generated, which of the stated schedules it is.
    std::vector<std::size_t> source;
    /// For each schedule generated, the horizon of the calendar it read.
    std::vector<ores::analytics::quant::domain::date_horizon> horizon;
    /// For each schedule generated, the codes of the calendars it read.
    std::vector<std::vector<std::string>> calendar_codes;
    std::vector<std::chrono::sys_days> dates;
    std::unique_ptr<bool[]> regular;
    std::vector<std::size_t> ends;
    /// The stated schedules that have no dates, and why.
    std::vector<schedule_rule_refusal> refusals;
};

/**
 * @brief Generates the period dates of @p stated in one pass of the schedule
 * engine.
 *
 * The rules are read by @c map_schedule_rules, the calendars are asked of
 * @p calendars once for the batch as @p actor_token, and the dates are
 * constructed by the quant component's @c construct_schedules.
 *
 * A schedule with no dates is named in @c refusals and the others are still
 * generated. A schedule is refused when its rules cannot be read, when its
 * calendar has no answer, when it starts before or ends after the horizon of
 * its calendar, and when the engine refuses it. The refusal of a schedule
 * past the horizon names the horizon.
 *
 * The engine refuses a batch as a whole, with a @c std::logic_error: an
 * argument it cannot read, or a date that leaves the horizon of a calendar.
 * When it refuses, each schedule is constructed alone, so that the refusal
 * falls on the schedule that caused it; a batch the engine accepts costs one
 * call. Any other exception is a fault and leaves this function.
 */
[[nodiscard]] ORES_TRADING_CORE_EXPORT generated_period_dates
generate_period_dates(std::span<const domain::instrument_schedule> stated,
                      const business_day_port& calendars,
                      std::string_view actor_token);

} // namespace ores::trading::service

#endif
