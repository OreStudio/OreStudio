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
#ifndef ORES_ANALYTICS_QUANT_SERVICE_SCHEDULE_CONSTRUCTION_HPP
#define ORES_ANALYTICS_QUANT_SERVICE_SCHEDULE_CONSTRUCTION_HPP

#include "ores.analytics.quant/domain/business_day_mask.hpp"
#include "ores.analytics.quant/domain/date_convention.hpp"
#include "ores.analytics.quant/service/business_day_adjustment.hpp"
#include "ores.analytics.quant/service/month_shift.hpp"
#include "ores.analytics.quant/service/unadjusted_dates.hpp"
#include <algorithm>
#include <chrono>
#include <cstddef>
#include <cstdint>
#include <iterator>
#include <span>
#include <stdexcept>
#include <utility>

namespace ores::analytics::quant::service {

/**
 * @brief How the dates of many legs are moved onto business days, one row
 * per leg, aligned with a @c schedule_rule_columns.
 */
struct schedule_adjustment_columns final {
    /// Moves the effective date and every date between the two ends.
    std::span<const domain::business_day_convention> convention;
    /// Moves the termination date.
    std::span<const domain::business_day_convention> termination_convention;
    /// Which of the calendars the leg is adjusted against.
    std::span<const std::uint32_t> calendar;
};

/// Where @c generate_schedule_dates stopped, and how many dates it wrote.
template <typename Dates, typename Regular, typename Ends>
struct schedule_dates_result final {
    Dates dates;
    Regular regular;
    Ends ends;
    std::size_t date_count;
};

namespace detail {

inline void check_schedule_adjustments(const schedule_rule_columns& legs,
                                       const schedule_adjustment_columns& adjustments,
                                       std::span<const domain::business_day_mask> calendars) {
    const auto leg_count = legs.size();
    if (adjustments.convention.size() != leg_count ||
        adjustments.termination_convention.size() != leg_count ||
        adjustments.calendar.size() != leg_count)
        throw std::invalid_argument(
            "The columns of a batch of schedule adjustments differ in length from its rules");
    for (std::size_t leg = 0; leg < leg_count; ++leg) {
        if (adjustments.calendar[leg] >= calendars.size())
            refuse_leg(leg, "the calendar is not one of those supplied");
    }
}

[[nodiscard]] inline leg_rules leg_at(const schedule_rule_columns& legs,
                                      const schedule_adjustment_columns& adjustments,
                                      std::size_t leg) noexcept {
    auto rules = leg_at(legs, leg);
    rules.convention = adjustments.convention[leg];
    rules.termination_convention = adjustments.termination_convention[leg];
    return rules;
}

/// @c adjust(date, convention) against one calendar held as a mask.
[[nodiscard]] inline auto adjuster_of(const domain::business_day_mask& calendar) noexcept {
    return [&calendar](std::chrono::sys_days date, domain::business_day_convention convention) {
        return adjust_day(
            date,
            convention,
            [&calendar](std::chrono::sys_days d) { return calendar.next_business_day(d); },
            [&calendar](std::chrono::sys_days d) { return calendar.previous_business_day(d); });
    };
}

[[nodiscard]] constexpr std::chrono::sys_days
last_day_of_month_of(std::chrono::sys_days date) noexcept {
    const std::chrono::year_month_day ymd{date};
    return std::chrono::sys_days{ymd.year() / ymd.month() / std::chrono::last};
}

/// Where leg @p leg starts in the flat columns that @p ends divides.
[[nodiscard]] inline std::size_t leg_begin(std::span<const std::size_t> ends,
                                           std::size_t leg) noexcept {
    return leg == 0 ? 0 : ends[leg - 1];
}

/// Whether @p ends divides @p date_count dates into legs: no offset is less
/// than the one before it and none passes the dates.
[[nodiscard]] inline bool divides(std::span<const std::size_t> ends,
                                  std::size_t date_count) noexcept {
    return std::ranges::is_sorted(ends) && (ends.empty() || ends.back() <= date_count);
}

} // namespace detail

/**
 * @brief Stage one of a schedule: the dates of every leg before any is moved.
 *
 * The generation phase of QuantLib's @c Schedule, for many legs in one call.
 * It is @c generate_unadjusted_dates with a calendar: a candidate that would
 * adjust to the day of the last kept date is dropped, so the dates that leave
 * are the ones adjustment will keep apart. The dates themselves are not
 * adjusted yet.
 *
 * @p regular is aligned with @p dates. The entry at a date states whether the
 * period that starts at that date is one tenor long. The entry at the last
 * date of a leg states nothing and is written @c true.
 *
 * @p dates and @p regular must each have room for
 * @c schedule_date_bound(legs) entries. Each is an iterator into storage and
 * not an inserter, because a backward leg is generated from its end and both
 * columns are then turned round in place.
 *
 * @throws std::invalid_argument as @c generate_unadjusted_dates, and if the
 * adjustment columns differ in length from the rules or name a calendar that
 * is not in @p calendars. Every leg is checked before any date is written.
 * @throws domain::horizon_exceeded if a candidate, or its roll, leaves the
 * horizon of the calendar of its leg. The output then holds no answer.
 */
template <std::bidirectional_iterator Dates,
          std::bidirectional_iterator Regular,
          std::output_iterator<std::size_t> Ends>
    requires std::indirectly_writable<Dates, std::chrono::sys_days> && std::permutable<Dates> &&
             std::indirectly_writable<Regular, bool> && std::permutable<Regular>
schedule_dates_result<Dates, Regular, Ends>
generate_schedule_dates(const schedule_rule_columns& legs,
                        const schedule_adjustment_columns& adjustments,
                        std::span<const domain::business_day_mask> calendars,
                        Dates dates,
                        Regular regular,
                        Ends ends) {
    detail::check_schedule_rules(legs);
    detail::check_schedule_adjustments(legs, adjustments, calendars);

    std::size_t written = 0;
    for (std::size_t leg = 0; leg < legs.size(); ++leg) {
        const auto rules = detail::leg_at(legs, adjustments, leg);
        const auto first_date = dates;
        const auto first_flag = regular;

        // The flag that arrives with a date belongs to the period that ends
        // there, so it is stored one place back, at the date that period
        // starts from in generation order.
        bool at_first = true;
        detail::generate_leg(rules,
                             detail::adjuster_of(calendars[adjustments.calendar[leg]]),
                             [&](std::chrono::sys_days date, bool is_regular) {
                                 *dates = date;
                                 ++dates;
                                 ++written;
                                 if (at_first) {
                                     at_first = false;
                                     return;
                                 }
                                 *regular = is_regular;
                                 ++regular;
                             });
        if (rules.rule == domain::date_generation_rule::backward) {
            std::reverse(first_date, dates);
            std::reverse(first_flag, regular);
        }
        detail::move_to_weekdays(rules.rule, first_date, dates);
        *regular = true;
        ++regular;

        *ends = written;
        ++ends;
    }

    return {std::move(dates), std::move(regular), std::move(ends), written};
}

/**
 * @brief Stage two of a schedule: every generated date moved onto a business
 * day, in place.
 *
 * The adjustment phase of QuantLib's @c Schedule. The effective date moves by
 * the leg's convention and the termination date by its termination
 * convention. The dates between them move by the convention.
 *
 * A leg that keeps month ends first carries each date between its two ends to
 * the last calendar day of its month, and then moves it by the convention.
 * The test for such a leg is not the one generation uses. Generation asks
 * whether the seed is the last calendar day of its month. This stage asks
 * whether the seed is at or after the last business day of its month, so a
 * seed on a Thursday before a long weekend that ends the month qualifies
 * here and not there.
 *
 * A date may pass its neighbour here. @c contract_schedule_dates removes it.
 *
 * @param dates The dates @c generate_schedule_dates wrote.
 * @param ends The end offsets it wrote, one per leg.
 *
 * @throws std::invalid_argument if the columns differ in length, name a
 * calendar that is not in @p calendars, or if @p ends does not divide
 * @p dates into legs.
 * @throws domain::horizon_exceeded if a date, or its roll, leaves the horizon
 * of the calendar of its leg. The schedule is not shortened to fit.
 */
inline void adjust_schedule_dates(const schedule_rule_columns& legs,
                                  const schedule_adjustment_columns& adjustments,
                                  std::span<const domain::business_day_mask> calendars,
                                  std::span<std::chrono::sys_days> dates,
                                  std::span<const std::size_t> ends) {
    detail::check_schedule_adjustments(legs, adjustments, calendars);
    if (ends.size() != legs.size() || !detail::divides(ends, dates.size()))
        throw std::invalid_argument("The end offsets of a batch of schedules do not fit its dates");

    for (std::size_t leg = 0; leg < legs.size(); ++leg) {
        const auto rules = detail::leg_at(legs, adjustments, leg);
        const auto& calendar = calendars[adjustments.calendar[leg]];
        const auto roll = detail::adjuster_of(calendar);
        const auto leg_dates =
            dates.subspan(detail::leg_begin(ends, leg), ends[leg] - detail::leg_begin(ends, leg));
        if (leg_dates.empty())
            continue;

        const auto interior = leg_dates.size() > 2 ? leg_dates.subspan(1, leg_dates.size() - 2) :
                                                     std::span<std::chrono::sys_days>{};
        const bool to_month_ends = !interior.empty() && rules.keeps_month_end() &&
                                   rules.seed() >= calendar.previous_business_day(
                                                       detail::last_day_of_month_of(rules.seed()));

        leg_dates.front() = roll(leg_dates.front(), rules.convention);
        if (leg_dates.size() > 1)
            leg_dates.back() = roll(leg_dates.back(), rules.termination_convention);
        for (auto& date : interior)
            date =
                roll(to_month_ends ? detail::last_day_of_month_of(date) : date, rules.convention);
    }
}

/**
 * @brief Stage three of a schedule: the dates adjustment carried onto or past
 * an end are removed, in place, and the columns are closed up.
 *
 * The contraction phase of QuantLib's @c Schedule. It reads no rule and no
 * calendar. A next-to-last date at or after the last date is removed, and the
 * last period is then regular only if the two were the same day. A second
 * date at or before the first is removed in the same way.
 *
 * @param dates The adjusted dates of every leg.
 * @param regular The flags aligned with @p dates.
 * @param ends The end offsets, one per leg; rewritten for the shorter legs.
 * @return The count of dates that remain, at the front of @p dates.
 *
 * @throws std::invalid_argument naming the leg, if fewer than two dates of a
 * leg remain, or if the columns do not fit one another.
 */
inline std::size_t contract_schedule_dates(std::span<std::chrono::sys_days> dates,
                                           std::span<bool> regular,
                                           std::span<std::size_t> ends) {
    if (regular.size() < dates.size() || !detail::divides(ends, dates.size()))
        throw std::invalid_argument("The columns of a batch of schedules do not fit one another");

    std::size_t read = 0;
    std::size_t write = 0;
    for (std::size_t leg = 0; leg < ends.size(); ++leg) {
        const auto leg_end = ends[leg];
        auto d = dates.subspan(read, leg_end - read);
        auto r = regular.subspan(read, leg_end - read);
        auto count = d.size();

        // One flag stands for each period, so a leg of n dates has n - 1.
        if (count >= 2 && d[count - 2] >= d[count - 1]) {
            if (count >= 3)
                r[count - 3] = d[count - 2] == d[count - 1];
            d[count - 2] = d[count - 1];
            --count;
        }
        if (count >= 2 && d[1] <= d[0]) {
            if (count >= 3)
                r[1] = d[1] == d[0];
            std::copy(d.begin() + 2, d.begin() + static_cast<std::ptrdiff_t>(count), d.begin() + 1);
            std::copy(r.begin() + 1, r.begin() + static_cast<std::ptrdiff_t>(count), r.begin());
            --count;
        }
        if (count < 2)
            detail::refuse_leg(leg, "adjustment leaves the schedule a single date");
        r[count - 1] = true;

        std::copy_n(d.begin(), count, dates.begin() + static_cast<std::ptrdiff_t>(write));
        std::copy_n(r.begin(), count, regular.begin() + static_cast<std::ptrdiff_t>(write));
        read = leg_end;
        write += count;
        ends[leg] = write;
    }
    return write;
}

/**
 * @brief The dates of every leg of @p legs: generated, adjusted and
 * contracted, in leg order.
 *
 * The three stages of a schedule in one call, each a pass over the whole
 * batch: @c generate_schedule_dates, @c adjust_schedule_dates and
 * @c contract_schedule_dates. The answer is the one QuantLib's @c Schedule
 * gives for the forward, the backward and the zero rule, and for the rules of
 * the third and the last Wednesday.
 *
 * The caller owns every column and nothing is allocated. @p dates and
 * @p regular must each hold @c schedule_date_bound(legs) entries or more, and
 * @p ends one entry per leg. The answer stands at the front of each: the
 * dates of leg @c i run from @c ends[i-1] to @c ends[i].
 *
 * Not built here: the rules of a credit roll date or of a business day of
 * the month, a separate convention for month ends, and the removal of the
 * first or the last date.
 *
 * @return The count of dates written.
 *
 * @throws std::length_error if a column is too short. Nothing is written.
 * @throws std::invalid_argument as the three stages. Nothing is written,
 * unless adjustment left a leg a single date.
 * @throws domain::horizon_exceeded as the first two stages. The output then
 * holds no answer.
 */
inline std::size_t construct_schedules(const schedule_rule_columns& legs,
                                       const schedule_adjustment_columns& adjustments,
                                       std::span<const domain::business_day_mask> calendars,
                                       std::span<std::chrono::sys_days> dates,
                                       std::span<bool> regular,
                                       std::span<std::size_t> ends) {
    const auto bound = schedule_date_bound(legs);
    if (dates.size() < bound || regular.size() < bound || ends.size() < legs.size())
        throw std::length_error("The columns for a batch of schedules are shorter than its bound");

    const auto generated = generate_schedule_dates(
        legs, adjustments, calendars, dates.begin(), regular.begin(), ends.begin());
    const auto leg_ends = ends.first(legs.size());
    adjust_schedule_dates(
        legs, adjustments, calendars, dates.first(generated.date_count), leg_ends);
    return contract_schedule_dates(
        dates.first(generated.date_count), regular.first(generated.date_count), leg_ends);
}

/**
 * @brief How the stated dates of many legs are arranged, one row per leg.
 *
 * @c calendar names an entry of the calendars passed with the batch.
 */
struct stated_date_columns final {
    std::span<const domain::business_day_convention> convention;
    std::span<const std::uint32_t> calendar;
    /// True when a date stated twice, or two that adjust to one day, stay as
    /// two dates.
    std::span<const bool> keep_duplicates;
};

/**
 * @brief The schedules of legs that state their dates, in place.
 *
 * What ORE's @c makeSchedule does for a block of dates: each date is adjusted
 * on the calendar of its leg by the convention of its leg, the dates of a leg
 * are put in order, and a day that then stands twice is kept once, unless the
 * leg keeps duplicates. A leg whose convention is unadjusted keeps its days,
 * which is QuantLib's @c Schedule from a list of dates.
 *
 * The dates of a leg may be stated in any order, as in ORE: no order is
 * refused, and the answer is in ascending order.
 *
 * Such a schedule states no period as regular or irregular, so there is no
 * column of flags.
 *
 * @param dates The stated dates of every leg; rewritten.
 * @param ends The end offsets, one per leg; rewritten for the shorter legs.
 * @return The count of dates that remain, at the front of @p dates.
 *
 * @throws std::invalid_argument if the columns differ in length, if @p ends
 * does not divide @p dates into legs, or, naming the leg, if a leg states no
 * date or names a calendar that is not in @p calendars. Every leg is checked
 * before any date is written.
 * @throws domain::horizon_exceeded if a date, or its roll, leaves the horizon
 * of the calendar of its leg. The output then holds no answer.
 */
inline std::size_t
construct_schedules_from_dates(const stated_date_columns& legs,
                               std::span<const domain::business_day_mask> calendars,
                               std::span<std::chrono::sys_days> dates,
                               std::span<std::size_t> ends) {
    const auto leg_count = ends.size();
    if (legs.convention.size() != leg_count || legs.calendar.size() != leg_count ||
        legs.keep_duplicates.size() != leg_count)
        throw std::invalid_argument(
            "The columns of a batch of stated dates differ in length from its schedules");
    if (!detail::divides(ends, dates.size()))
        throw std::invalid_argument("The end offsets of a batch of schedules do not fit its dates");
    for (std::size_t leg = 0; leg < leg_count; ++leg) {
        if (ends[leg] == detail::leg_begin(ends, leg))
            detail::refuse_leg(leg, "the schedule states no date");
        if (legs.calendar[leg] >= calendars.size())
            detail::refuse_leg(leg, "the calendar is not one of those supplied");
    }

    std::size_t read = 0;
    std::size_t write = 0;
    for (std::size_t leg = 0; leg < leg_count; ++leg) {
        const auto leg_end = ends[leg];
        const auto stated = dates.subspan(read, leg_end - read);
        const auto adjust = detail::adjuster_of(calendars[legs.calendar[leg]]);
        for (auto& date : stated)
            date = adjust(date, legs.convention[leg]);
        std::ranges::sort(stated);
        const auto kept =
            legs.keep_duplicates[leg] ? stated.end() : std::ranges::unique(stated).begin();
        const auto count = static_cast<std::size_t>(kept - stated.begin());

        std::copy_n(stated.begin(), count, dates.begin() + static_cast<std::ptrdiff_t>(write));
        read = leg_end;
        write += count;
        ends[leg] = write;
    }
    return write;
}

/**
 * @brief Ends every schedule at the truncation date of its leg, in place.
 *
 * QuantLib's @c Schedule::until, for many legs in one call. The dates after
 * the truncation date are removed. A truncation date that is not a date of
 * the schedule becomes its last date, and the period that ends there is not
 * regular. A truncation date at or after the last date leaves the leg as it
 * is.
 *
 * The columns are those of @c construct_schedules. The dates of a leg are in
 * order. QuantLib holds one flag for each period; here the flag of a period
 * stands at the date the period starts from, and the flag at the last date
 * of a leg states nothing and is written @c true.
 *
 * @param truncation One date per leg.
 * @return The count of dates that remain, at the front of @p dates.
 *
 * @throws std::invalid_argument if the columns do not fit one another, or,
 * naming the leg, if a leg has no date or its truncation date is not after
 * its first date. Every leg is checked before any date is written.
 */
inline std::size_t truncate_schedules_until(std::span<std::chrono::sys_days> dates,
                                            std::span<bool> regular,
                                            std::span<std::size_t> ends,
                                            std::span<const std::chrono::sys_days> truncation) {
    if (regular.size() < dates.size() || truncation.size() != ends.size() ||
        !detail::divides(ends, dates.size()))
        throw std::invalid_argument("The columns of a batch of schedules do not fit one another");
    for (std::size_t leg = 0; leg < ends.size(); ++leg) {
        const auto begin = detail::leg_begin(ends, leg);
        if (ends[leg] == begin)
            detail::refuse_leg(leg, "the schedule has no date");
        if (truncation[leg] <= dates[begin])
            detail::refuse_leg(leg, "the truncation date is not after the first date");
    }

    std::size_t read = 0;
    std::size_t write = 0;
    for (std::size_t leg = 0; leg < ends.size(); ++leg) {
        const auto leg_end = ends[leg];
        const auto d = dates.subspan(read, leg_end - read);
        const auto r = regular.subspan(read, leg_end - read);
        auto count = d.size();

        if (truncation[leg] < d[count - 1]) {
            // The first date is before the truncation date, so one date or
            // more stays, and one or more leaves room for the new end.
            while (d[count - 1] > truncation[leg])
                --count;
            if (d[count - 1] != truncation[leg]) {
                r[count - 1] = false;
                d[count] = truncation[leg];
                ++count;
            }
            r[count - 1] = true;
        }

        std::copy_n(d.begin(), count, dates.begin() + static_cast<std::ptrdiff_t>(write));
        std::copy_n(r.begin(), count, regular.begin() + static_cast<std::ptrdiff_t>(write));
        read = leg_end;
        write += count;
        ends[leg] = write;
    }
    return write;
}

/**
 * @brief Starts every schedule at the truncation date of its leg, in place.
 *
 * QuantLib's @c Schedule::after, for many legs in one call. The dates before
 * the truncation date are removed. A truncation date that is not a date of
 * the schedule becomes its first date, and the period that starts there is
 * not regular. A truncation date at or before the first date leaves the leg
 * as it is.
 *
 * The columns are those of @c construct_schedules. The dates of a leg are in
 * order.
 *
 * @param truncation One date per leg.
 * @return The count of dates that remain, at the front of @p dates.
 *
 * @throws std::invalid_argument if the columns do not fit one another, or,
 * naming the leg, if a leg has no date or its truncation date is not before
 * its last date. Every leg is checked before any date is written.
 */
inline std::size_t truncate_schedules_after(std::span<std::chrono::sys_days> dates,
                                            std::span<bool> regular,
                                            std::span<std::size_t> ends,
                                            std::span<const std::chrono::sys_days> truncation) {
    if (regular.size() < dates.size() || truncation.size() != ends.size() ||
        !detail::divides(ends, dates.size()))
        throw std::invalid_argument("The columns of a batch of schedules do not fit one another");
    for (std::size_t leg = 0; leg < ends.size(); ++leg) {
        const auto begin = detail::leg_begin(ends, leg);
        if (ends[leg] == begin)
            detail::refuse_leg(leg, "the schedule has no date");
        if (truncation[leg] >= dates[ends[leg] - 1])
            detail::refuse_leg(leg, "the truncation date is not before the last date");
    }

    std::size_t read = 0;
    std::size_t write = 0;
    for (std::size_t leg = 0; leg < ends.size(); ++leg) {
        const auto leg_end = ends[leg];
        const auto d = dates.subspan(read, leg_end - read);
        const auto r = regular.subspan(read, leg_end - read);
        std::size_t first = 0;

        if (truncation[leg] > d[0]) {
            // The last date is after the truncation date, so the search ends
            // on a date, and a date before it leaves room for the new start.
            while (d[first] < truncation[leg])
                ++first;
            if (d[first] != truncation[leg]) {
                --first;
                d[first] = truncation[leg];
                r[first] = false;
            }
        }
        const auto count = d.size() - first;

        std::copy_n(d.begin() + static_cast<std::ptrdiff_t>(first),
                    count,
                    dates.begin() + static_cast<std::ptrdiff_t>(write));
        std::copy_n(r.begin() + static_cast<std::ptrdiff_t>(first),
                    count,
                    regular.begin() + static_cast<std::ptrdiff_t>(write));
        read = leg_end;
        write += count;
        ends[leg] = write;
    }
    return write;
}

} // namespace ores::analytics::quant::service

#endif
