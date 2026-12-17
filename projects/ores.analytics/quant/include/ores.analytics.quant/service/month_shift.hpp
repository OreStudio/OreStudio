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
#ifndef ORES_ANALYTICS_QUANT_SERVICE_MONTH_SHIFT_HPP
#define ORES_ANALYTICS_QUANT_SERVICE_MONTH_SHIFT_HPP

#include <chrono>

namespace ores::analytics::quant::service {

/**
 * @brief The date @p months calendar months from @p date -- the month step of
 * QuantLib's @c Date::advance.
 *
 * The day of the month is kept. A day the target month does not have becomes
 * its last day, so 31 January plus one month is the last day of February.
 * With @p to_month_end the result is the last day of the target month whatever
 * the day of @p date, which is how a schedule that starts at a month end stays
 * at month ends.
 *
 * The one statement of this step: the single-date @c add_period and the
 * schedule generator both call it.
 */
[[nodiscard]] constexpr std::chrono::year_month_day
shift_months(std::chrono::year_month_day date, int months, bool to_month_end = false) noexcept {
    const auto target =
        std::chrono::year_month{date.year(), date.month()} + std::chrono::months{months};
    const std::chrono::year_month_day_last last{target / std::chrono::last};
    if (to_month_end || date.day() > last.day())
        return std::chrono::year_month_day{last};
    return target / date.day();
}

/// Whether @p date is the last calendar day of its month. No calendar is
/// read: a Saturday 31st answers true.
[[nodiscard]] constexpr bool is_last_day_of_month(std::chrono::year_month_day date) noexcept {
    return date == std::chrono::year_month_day{date.year() / date.month() / std::chrono::last};
}

} // namespace ores::analytics::quant::service

#endif
