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
#ifndef ORES_REFDATA_CORE_SERVICE_CALENDAR_MATERIALISATION_SERVICE_HPP
#define ORES_REFDATA_CORE_SERVICE_CALENDAR_MATERIALISATION_SERVICE_HPP

#include "ores.database/domain/context.hpp"
#include "ores.logging/logger.hpp"
#include "ores.refdata.api/messaging/calendar_materialisation_protocol.hpp"
#include "ores.refdata.core/export.hpp"
#include <chrono>
#include <cstddef>
#include <cstdint>
#include <functional>
#include <optional>
#include <string>
#include <vector>

namespace ores::refdata::service {

/**
 * @brief Instantiates a calendar template's rules/exceptions into
 * materialised calendar_dates rows, on demand.
 *
 * Two-stage design (see the parent task's plan): calendar (+
 * calendar_rule / calendar_exception for base-less templates) is the
 * *rule* -- what to compute. calendar_dates is the *instantiation* --
 * the computed result every reader (UI, tenor/schedule date-math)
 * actually queries. This service is the only writer of calendar_dates;
 * regeneration is on-demand (a "regenerate up to <year>" command), not
 * a cron job, and only ever extends the materialised horizon forward --
 * it never recomputes or discards dates already stored below the
 * existing watermark.
 *
 * Base-less calendars (calendar.base_calendar_code is null --
 * QuantLib-transcribed or a genuinely new user template) are
 * instantiated directly via ores.analytics.quant's batch rule engine
 * from their own calendar_rule / calendar_exception rows. A calendar
 * with a base (a user template layered on another template via
 * base_calendar_code) is instantiated by copying its base's already-
 * materialised calendar_dates and overlaying its own calendar_exception
 * rows on top -- the base must already be materialised at least as far
 * as the requested horizon, resolved recursively for chains of
 * user templates based on other user templates.
 */
class ORES_REFDATA_CORE_EXPORT calendar_materialisation_service {
private:
    inline static std::string_view logger_name =
        "ores.refdata.service.calendar_materialisation_service";

    [[nodiscard]] static auto& lg() {
        using namespace ores::logging;
        static auto instance = make_logger(logger_name);
        return instance;
    }

public:
    using context = ores::database::context;

    /**
     * @brief Called as each calendar of a build is done, with how many are
     * done, how many the build has and the code of the one just done.
     */
    using progress_callback =
        std::function<void(std::size_t done, std::size_t total, const std::string& calendar)>;

    explicit calendar_materialisation_service(const context& ctx);

    /**
     * @brief Regenerates (extends) a single calendar's materialised
     * dates up to @p end_year, resolving its base chain if it has one.
     *
     * @param calendar_code The calendar to regenerate.
     * @param end_year Last year (inclusive) to materialise up to. When
     * absent, falls back to the
     * calendar.materialisation.end_horizon system setting (or a
     * built-in default if that setting is not configured).
     * @return Number of calendar_date rows written.
     * @throws std::runtime_error if calendar_code does not exist, or a
     * base_calendar_code cycle is detected.
     */
    std::size_t regenerate(const std::string& calendar_code,
                           std::optional<std::chrono::year> end_year = std::nullopt);

    /**
     * @brief Regenerates (extends) every calendar's materialised
     * dates up to @p end_year.
     *
     * @return Number of calendar_date rows written, summed across all
     * calendars.
     */
    std::size_t regenerate_all(std::optional<std::chrono::year> end_year = std::nullopt,
                               const progress_callback& progress = {});

    /**
     * @brief Regenerates the calendars in use, and fails on the first one
     * that cannot be built.
     *
     * A calendar is in use when a currency or a currency pair convention
     * names it, and when a calendar name of ORE stands for it. A stated
     * schedule and an index convention name their calendar in ORE's words,
     * so the second set holds the calendars the schedule engine can be asked
     * for. A name that stands for a calendar that is not defined adds
     * nothing.
     *
     * @return Number of calendar_date rows written, summed across them.
     */
    std::size_t regenerate_in_use(std::optional<std::chrono::year> end_year = std::nullopt,
                                  const progress_callback& progress = {});

    /**
     * @brief The rows removed and the calendars they came from.
     */
    struct purge_result final {
        std::size_t rows_removed = 0;
        std::size_t calendars_purged = 0;
    };

    /**
     * @brief Removes this tenant's copies of the days the installation owns.
     *
     * A calendar of the installation's is read from the system tenant, so a
     * tenant's own rows for it are stale: the party read prefers them, and they
     * mask the installation's later days. This removes them and leaves the
     * installation's copy alone. A calendar the caller owns keeps its days,
     * because they are the tenant's own.
     *
     * The command is idempotent: a second run finds nothing to remove. The
     * table's delete policy confines it to the caller's tenant.
     *
     * @param calendar_code Purge one calendar; absent means every calendar the
     *        installation owns.
     * @throws std::runtime_error if the named calendar does not exist.
     */
    [[nodiscard]] purge_result
    purge_shared_copies(std::optional<std::string> calendar_code = std::nullopt);

    /**
     * @brief The days this service wrote or removed since it was made: each
     * calendar once, with the span of days it changed, in the order it first
     * changed them.
     */
    [[nodiscard]] const std::vector<ores::refdata::messaging::calendar_days_change>&
    changes() const {
        return changes_;
    }

private:
    /// The most rows one write of the days carries. It stays well below the
    /// bound of 100000 rows of the calendar date write function, so that one
    /// write ends well within the minute each progress report gives systemd.
    static constexpr std::size_t batch_rows = 20000;

    /**
     * @brief Builds the days the named calendars do not hold yet.
     *
     * Reads the calendars, the settings, the rules, the exceptions and the
     * span of days already held once; computes every chain's root in one
     * call of the rule engine; and writes the new days in sets of at most
     * batch_rows. A calendar of another tenant is left to its owner.
     *
     * @param stop_on_error Throw on a calendar that does not exist, whose
     * base chain does not end or whose days the store refuses, rather than
     * log it and build the rest. When a set is refused and this is false, the
     * set is written again one calendar at a time.
     */
    std::size_t build(const std::vector<std::string>& codes,
                      std::optional<std::chrono::year> end_year,
                      const progress_callback& progress,
                      bool stop_on_error);

    /// Adds the days from @p first to @p last of @p calendar_code to the
    /// changes, widening the span the calendar already has.
    void record_change(const std::string& calendar_code,
                       std::chrono::year_month_day first,
                       std::chrono::year_month_day last);

    context ctx_;
    std::vector<ores::refdata::messaging::calendar_days_change> changes_;
};

}

#endif
