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
#ifndef ORES_TRADING_CORE_REPOSITORY_GENERATED_SCHEDULE_HORIZON_QUERIES_HPP
#define ORES_TRADING_CORE_REPOSITORY_GENERATED_SCHEDULE_HORIZON_QUERIES_HPP

#include "ores.database/domain/context_fwd.hpp"
#include "ores.trading.api/domain/generated_schedule.hpp"
#include "ores.trading.core/export.hpp"
#include <chrono>
#include <string>
#include <vector>

namespace ores::trading::repository {

/**
 * @brief Reads the current generated schedules of the tenant whose horizon
 * shares a day with the days from @p first to @p last, and which were read
 * from one of the calendars @p calendar_codes names.
 *
 * The read is bounded below by the end of the horizon, which an index holds,
 * so days past every horizon, which is what an extension of a calendar
 * writes, cost one probe of that index.
 */
ORES_TRADING_CORE_EXPORT std::vector<domain::generated_schedule>
read_current_generated_schedules_in_horizon(const ores::database::context& ctx,
                                            std::chrono::year_month_day first,
                                            std::chrono::year_month_day last,
                                            const std::vector<std::string>& calendar_codes);

}

#endif
