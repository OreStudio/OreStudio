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
#ifndef ORES_ANALYTICS_QUANT_SERVICE_FIXING_DATES_HPP
#define ORES_ANALYTICS_QUANT_SERVICE_FIXING_DATES_HPP

#include "ores.analytics.quant/domain/business_day_mask.hpp"
#include "ores.analytics.quant/domain/date_convention.hpp"
#include "ores.analytics.quant/service/business_day_adjustment.hpp"
#include "ores.analytics.quant/service/schedule_construction.hpp"
#include <chrono>
#include <cstddef>
#include <cstdint>
#include <iterator>
#include <span>
#include <stdexcept>
#include <utility>

namespace ores::analytics::quant::service {

/**
 * @brief How the legs of a batch observe their index, one row per leg,
 * aligned with the schedules the fixing dates are derived from.
 */
struct fixing_rule_columns final {
    std::span<const domain::fixing_observation> observation;
    /// The business days between a fixing and the date it applies to: the
    /// fixing days of a term index, or the lookback of an overnight leg.
    std::span<const int> lag_days;
    /// For a term rate, how a reference date moves when the lag is zero. For
    /// an overnight rate, how each day of the period moves onto a business
    /// day of the fixing calendar.
    std::span<const domain::business_day_convention> convention;
    /// Fix a term rate at the end of its period and not at the start.
    std::span<const bool> in_arrears;
    /// Which of the calendars the index fixes on.
    std::span<const std::uint32_t> calendar;
};

/// Where @c derive_fixing_dates stopped, and how many dates it wrote.
template <typename Dates, typename Ends>
struct fixing_dates_result final {
    Dates dates;
    Ends ends;
    std::size_t date_count;
};

/// The longest lag a leg may state, in business days.
inline constexpr int max_fixing_lag_days = 366;

/**
 * @brief The dates each leg needs a fixing for, derived from its schedule.
 *
 * The periods are the ones a schedule states: leg @c i owns the dates of
 * @p schedule_dates from @c schedule_ends[i-1] to @c schedule_ends[i], and
 * each pair of neighbours is one period. No date is generated a second time.
 *
 * A leg that observes once per period yields one fixing date per period:
 * QuantLib's @c FloatingRateCoupon. The reference date is the start of the
 * period, or its end for a leg that fixes in arrears. The fixing date is the
 * reference date walked back by the lag in business days of the fixing
 * calendar, so it is a business day whatever the reference date was. With a
 * lag of zero nothing is walked, and the reference date moves by the
 * convention of the leg instead. The convention is a column and has no
 * default here; QuantLib's default for it is preceding.
 *
 * A leg that observes daily yields the fixing dates of QuantLib's
 * @c OvernightIndexedCoupon. The value dates of a period are its days from
 * start to end, each moved by the convention onto the fixing calendar, each
 * kept once. Every value date but the last needs a fixing, because the last
 * ends the final overnight deposit. With a lookback, each fixing date is its
 * value date walked back by the lag. The value dates ascend, because no
 * convention moves a day before the day an earlier day moved to.
 *
 * An algorithm in the form of the standard library's: it reads columns the
 * caller owns, writes through two iterators the caller owns, allocates
 * nothing, and returns where it stopped. @p dates receives the fixing dates
 * of every leg in order, and @p ends one end offset per leg.
 *
 * Not derived here: a lockout, the telescopic form of a daily leg, and a
 * fixing date stated on the trade.
 *
 * @throws std::invalid_argument naming the leg, if the columns differ in
 * length from the schedules, the end offsets do not divide the schedule dates
 * into legs, a leg has fewer than two dates, a lag is negative or longer
 * than @c max_fixing_lag_days, a calendar is not in @p calendars, or a period
 * of a daily leg holds one value date. Every condition but that last one is
 * checked before any date is written.
 * @throws domain::horizon_exceeded if a date, or its walk, leaves the horizon
 * of the fixing calendar of its leg.
 *
 * Two of these can occur after the legs before the refused leg are written:
 * a daily period of one value date, and @c domain::horizon_exceeded. The
 * output is then partial and holds no answer; a caller that reuses its
 * storage must discard what was written.
 */
template <std::output_iterator<std::chrono::sys_days> Dates, std::output_iterator<std::size_t> Ends>
fixing_dates_result<Dates, Ends>
derive_fixing_dates(std::span<const std::chrono::sys_days> schedule_dates,
                    std::span<const std::size_t> schedule_ends,
                    const fixing_rule_columns& rules,
                    std::span<const domain::business_day_mask> calendars,
                    Dates dates,
                    Ends ends) {
    using domain::fixing_observation;

    const auto leg_count = schedule_ends.size();
    if (rules.observation.size() != leg_count || rules.lag_days.size() != leg_count ||
        rules.convention.size() != leg_count || rules.in_arrears.size() != leg_count ||
        rules.calendar.size() != leg_count)
        throw std::invalid_argument(
            "The columns of a batch of fixing rules differ in length from its schedules");
    if (!detail::divides(schedule_ends, schedule_dates.size()))
        throw std::invalid_argument("The end offsets of a batch of schedules do not fit its dates");

    for (std::size_t leg = 0; leg < leg_count; ++leg) {
        if (schedule_ends[leg] - detail::leg_begin(schedule_ends, leg) < 2)
            detail::refuse_leg(leg, "the schedule has fewer than two dates");
        if (rules.lag_days[leg] < 0)
            detail::refuse_leg(leg, "the fixing lag is negative");
        if (rules.lag_days[leg] > max_fixing_lag_days)
            detail::refuse_leg(leg, "the fixing lag is longer than any index states");
        if (rules.calendar[leg] >= calendars.size())
            detail::refuse_leg(leg, "the fixing calendar is not one of those supplied");
        switch (rules.observation[leg]) {
            case fixing_observation::per_period:
            case fixing_observation::daily:
                break;
            default:
                detail::refuse_leg(leg, "the fixing observation is not one this engine derives");
        }
    }

    std::size_t written = 0;
    const auto emit = [&](std::chrono::sys_days date) {
        *dates = date;
        ++dates;
        ++written;
    };

    for (std::size_t leg = 0; leg < leg_count; ++leg) {
        const auto& calendar = calendars[rules.calendar[leg]];
        const auto next = [&calendar](std::chrono::sys_days d) {
            return calendar.next_business_day(d);
        };
        const auto previous = [&calendar](std::chrono::sys_days d) {
            return calendar.previous_business_day(d);
        };
        const auto convention = rules.convention[leg];
        const int lag = rules.lag_days[leg];
        const auto fixing_of = [&](std::chrono::sys_days date) {
            return advance_business_days(date, -lag, convention, next, previous);
        };

        const auto begin = detail::leg_begin(schedule_ends, leg);
        const auto periods = schedule_dates.subspan(begin, schedule_ends[leg] - begin);

        for (std::size_t i = 0; i + 1 < periods.size(); ++i) {
            const auto start = periods[i];
            const auto end = periods[i + 1];

            if (rules.observation[leg] == fixing_observation::per_period) {
                emit(fixing_of(rules.in_arrears[leg] ? end : start));
                continue;
            }

            // The value date last seen waits until the next one shows that
            // it is not the last of the period.
            auto value_date = adjust_day(start, convention, next, previous);
            bool any = false;
            for (auto day = start + std::chrono::days{1}; day <= end; ++day) {
                const auto moved = adjust_day(day, convention, next, previous);
                if (moved == value_date)
                    continue;
                emit(fixing_of(value_date));
                value_date = moved;
                any = true;
            }
            if (!any)
                detail::refuse_leg(leg, "a period of a daily leg holds a single value date");
        }

        *ends = written;
        ++ends;
    }

    return {std::move(dates), std::move(ends), written};
}

} // namespace ores::analytics::quant::service

#endif
