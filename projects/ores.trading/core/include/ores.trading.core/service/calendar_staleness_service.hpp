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
#ifndef ORES_TRADING_CORE_SERVICE_CALENDAR_STALENESS_SERVICE_HPP
#define ORES_TRADING_CORE_SERVICE_CALENDAR_STALENESS_SERVICE_HPP

#include "ores.database/domain/context.hpp"
#include "ores.refdata.api/messaging/calendar_materialisation_protocol.hpp"
#include "ores.trading.api/domain/generated_schedule.hpp"
#include "ores.trading.core/export.hpp"
#include <chrono>
#include <cstddef>
#include <span>
#include <vector>

namespace ores::trading::service {

/**
 * @brief How much later than a change of calendar days a schedule may have
 * been computed and still be marked.
 *
 * The time of the change is refdata's clock and the time of a run is this
 * service's, so the two can disagree. A schedule computed just after a change
 * is marked as well: one run more than needed, where a schedule computed just
 * before and left unmarked would read as current with old days.
 */
inline constexpr std::chrono::minutes calendar_clock_allowance{5};

/// The most generated schedules one transaction marks stale.
inline constexpr std::size_t max_stale_marks = 1000;

/**
 * @brief The positions in @p schedules of those a change of calendar days
 * makes stale, in order.
 *
 * A schedule is made stale when it is not stale already, was computed no
 * later than @p changed_at and @c calendar_clock_allowance, and read one of
 * the changed calendars over a horizon that shares a day with the days that
 * changed.
 */
[[nodiscard]] ORES_TRADING_CORE_EXPORT std::vector<std::size_t>
stale_by_calendar(std::span<const domain::generated_schedule> schedules,
                  std::span<const ores::refdata::messaging::calendar_days_change> changes,
                  std::chrono::system_clock::time_point changed_at);

/**
 * @brief Marks stale the generated schedules of one tenant that a change of
 * calendar days makes stale.
 *
 * The schedules are read once for the whole notice and written in
 * transactions of at most @c max_stale_marks rows. Each row is written over
 * the version that was read. A row that a run of the engine replaced in the
 * meantime is read again and judged again, because the run may have read the
 * changed days.
 */
class ORES_TRADING_CORE_EXPORT calendar_staleness_service final {
public:
    using context = ores::database::context;

    /// @param ctx A context of the tenant whose schedules to mark.
    explicit calendar_staleness_service(const context& ctx);

    /// Marks the schedules @p notice makes stale; answers how many.
    std::size_t mark(const ores::refdata::messaging::calendar_days_changed_event& notice);

private:
    context ctx_;
};

}

#endif
