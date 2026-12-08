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
#ifndef ORES_ANALYTICS_QUANT_SERVICE_BUSINESS_DAY_ADJUSTMENT_HPP
#define ORES_ANALYTICS_QUANT_SERVICE_BUSINESS_DAY_ADJUSTMENT_HPP

#include "ores.analytics.quant/domain/business_day_mask.hpp"
#include "ores.analytics.quant/domain/date_convention.hpp"
#include <algorithm>
#include <chrono>
#include <concepts>
#include <iterator>
#include <ranges>
#include <stdexcept>

namespace ores::analytics::quant::service {

/**
 * @brief One date moved by @p convention -- the rule of QuantLib's
 * @c Calendar::adjust, stated once.
 *
 * The rule needs two answers from a calendar and nothing else: the first
 * business day at or after a date, and the last at or before it. The caller
 * supplies both, so the same rule serves a calendar walked a day at a time
 * and a calendar held as a mask.
 *
 * The modified conventions have a month-end step. A roll that leaves the
 * month of the date it started from is discarded, and the date is rolled the
 * other way from where it stood. The half-month form also discards a roll
 * that crosses from the first fifteen days of the month into the rest.
 *
 * @param next The first business day at or after its argument.
 * @param previous The last business day at or before its argument.
 */
template <typename Next, typename Previous>
    requires std::invocable<Next&, std::chrono::sys_days> &&
             std::invocable<Previous&, std::chrono::sys_days>
[[nodiscard]] std::chrono::sys_days adjust_day(std::chrono::sys_days date,
                                               domain::business_day_convention convention,
                                               Next&& next,
                                               Previous&& previous) {
    using domain::business_day_convention;
    using std::chrono::day;
    using std::chrono::year_month_day;

    switch (convention) {
        case business_day_convention::unadjusted:
            return date;

        case business_day_convention::following:
            return next(date);

        case business_day_convention::modified_following:
        case business_day_convention::half_month_modified_following: {
            const std::chrono::sys_days rolled = next(date);
            if (rolled == date)
                return date;
            const year_month_day from{date};
            const year_month_day to{rolled};
            if (to.month() != from.month())
                return previous(date);
            if (convention == business_day_convention::half_month_modified_following &&
                from.day() <= day{15} && to.day() > day{15})
                return previous(date);
            return rolled;
        }

        case business_day_convention::preceding:
            return previous(date);

        case business_day_convention::modified_preceding: {
            const std::chrono::sys_days rolled = previous(date);
            if (rolled == date)
                return date;
            if (year_month_day{rolled}.month() != year_month_day{date}.month())
                return next(date);
            return rolled;
        }

        case business_day_convention::nearest: {
            const std::chrono::sys_days forwards = next(date);
            if (forwards == date)
                return date;
            const std::chrono::sys_days backwards = previous(date);
            // A date as far from one neighbour as from the other takes the
            // later one.
            return forwards - date <= date - backwards ? forwards : backwards;
        }
    }
    throw std::invalid_argument("Unrecognised business day convention");
}

/**
 * @brief One date moved by @p count business days -- the day-counted branch
 * of QuantLib's @c Calendar::advance, stated once.
 *
 * A positive count walks on and a negative count walks back. The walk starts
 * from @p date as it stands, which need not be a business day, and each step
 * lands on a business day, so no convention applies to the result. A count of
 * zero does not walk: the date is moved by @p convention instead, which is
 * the only use the convention has.
 *
 * @param next The first business day at or after its argument.
 * @param previous The last business day at or before its argument.
 */
template <typename Next, typename Previous>
    requires std::invocable<Next&, std::chrono::sys_days> &&
             std::invocable<Previous&, std::chrono::sys_days>
[[nodiscard]] std::chrono::sys_days
advance_business_days(std::chrono::sys_days date,
                      int count,
                      domain::business_day_convention convention,
                      Next&& next,
                      Previous&& previous) {
    if (count == 0)
        return adjust_day(date, convention, next, previous);
    for (; count > 0; --count)
        date = next(date + std::chrono::days{1});
    for (; count < 0; ++count)
        date = previous(date - std::chrono::days{1});
    return date;
}

/**
 * @brief Moves every date of @p dates by @p convention against @p calendar
 * and writes the results to @p out, in order.
 *
 * An algorithm in the form of @c std::ranges::transform: it reads a range,
 * writes through an iterator the caller owns, allocates nothing, and returns
 * where it stopped in both. The dates are @c std::chrono::sys_days, so a date
 * that is already a business day costs one check against the horizon and one
 * bit test.
 *
 * @p calendar may be a joint calendar. It is built once, before the call, and
 * not once per date.
 *
 * @throws domain::horizon_exceeded if a date is outside the horizon of
 * @p calendar, or if its roll would leave that horizon. The nearest
 * convention looks both ways, so it refuses a date whose roll in either
 * direction leaves the horizon.
 */
template <std::ranges::input_range Dates, std::weakly_incrementable Out>
    requires std::convertible_to<std::ranges::range_reference_t<Dates>, std::chrono::sys_days> &&
             std::indirectly_writable<Out, std::chrono::sys_days>
std::ranges::in_out_result<std::ranges::borrowed_iterator_t<Dates>, Out>
adjust(Dates&& dates,
       Out out,
       domain::business_day_convention convention,
       const domain::business_day_mask& calendar) {
    const auto next = [&calendar](std::chrono::sys_days d) {
        return calendar.next_business_day(d);
    };
    const auto previous = [&calendar](std::chrono::sys_days d) {
        return calendar.previous_business_day(d);
    };

    auto first = std::ranges::begin(dates);
    const auto last = std::ranges::end(dates);
    for (; first != last; ++first, ++out) {
        const std::chrono::sys_days date = *first;
        *out = adjust_day(date, convention, next, previous);
    }
    return {std::move(first), std::move(out)};
}

} // namespace ores::analytics::quant::service

#endif
