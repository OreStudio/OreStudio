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
#ifndef ORES_ANALYTICS_QUANT_DOMAIN_DATE_CONVENTION_HPP
#define ORES_ANALYTICS_QUANT_DOMAIN_DATE_CONVENTION_HPP

#include "ores.analytics.quant/export.hpp"
#include <compare>
#include <cstdint>
#include <string>
#include <string_view>

namespace ores::analytics::quant::domain {

/// How a date that falls on a non-business day moves to one that does not.
/// Enumerator for enumerator this is QuantLib's @c BusinessDayConvention
/// (ql/time/businessdayconvention.hpp), in its order, so a reader who knows
/// QuantLib reads this without a comment.
enum class business_day_convention {
    /// The date is returned exactly as it stands, business day or not.
    unadjusted,
    /// The next business day, however far away.
    following,
    /// @c following, unless that crosses into the next month, in which case
    /// the previous business day instead.
    modified_following,
    /// The previous business day, however far back.
    preceding,
    /// @c preceding, unless that crosses into the previous month, in which
    /// case the next business day instead.
    modified_preceding,
    /// Whichever of the two neighbouring business days is closer; a date
    /// equidistant from both takes the later one.
    nearest,
    /// @c modified_following, except that a date in the second half of a
    /// month may roll back into that same half rather than into the previous
    /// month -- see @c calendar_arithmetic::adjust for the exact boundary.
    half_month_modified_following,
};

/**
 * @brief A length in calendar units.
 *
 * QuantLib's @c TimeUnit, restricted to the units a tenor or an offset may
 * carry: @c once is absent because this engine has no zero-length period --
 * @c none stands in its place and means "no period at all", which every call
 * site must treat as its own case rather than as a length of zero.
 */
enum class period_unit {
    /// Denominated in days. In QuantLib's @c Calendar::advance a day-counted
    /// period walks *business* days, while in @c Date::advance it does not;
    /// calendar_arithmetic keeps that distinction rather than hiding it.
    day,
    week,
    month,
    year,
    /// No unit: an absent period. Distinct from a length of zero days.
    none,
};

/**
 * @brief A signed count of calendar units.
 *
 * The unit is always stated, so a period can never mean "however many of
 * whatever was assumed".
 */
struct date_period final {
    period_unit unit = period_unit::none;
    int multiplier = 0;

    /// True when this states no length at all -- the shape every call site
    /// must reject or treat as a fallback, never silently read as zero.
    [[nodiscard]] bool is_empty() const noexcept {
        return unit == period_unit::none;
    }

    friend bool operator==(const date_period&, const date_period&) = default;
};

/// How often a floating leg observes its index within one period.
enum class fixing_observation : std::uint8_t {
    /// Once: a term rate, fixed for the whole period.
    per_period,
    /// On every business day of the period: an overnight rate, compounded or
    /// averaged over the period.
    daily,
};

/**
 * @brief How a schedule's dates are generated -- QuantLib's
 * @c DateGeneration::Rule, restricted to the rules this engine generates.
 *
 * The direction decides where a period shorter than the tenor falls: at the
 * start when the dates are counted back from the end, and at the end when
 * they are counted on from the start.
 *
 * Not here: the credit rules, the two rules that count business days of a
 * month, and the weekday rules that no ORE document can state, which are
 * the third Thursday, the third Friday, the Monday and the Tuesday after
 * it, and the third Wednesday with both ends moved.
 */
enum class date_generation_rule : std::uint8_t {
    /// Counted back from the termination date; a short period falls first.
    backward,
    /// Counted on from the effective date; a short period falls last.
    forward,
    /// The effective date and the termination date and nothing between.
    zero,
    /// Counted on as forward; each date between the two ends is then the
    /// third Wednesday of its month.
    third_wednesday,
    /// Counted on as forward; each date between the two ends is then the
    /// last Wednesday of its month.
    last_wednesday,
};

/**
 * @brief Orders two periods as QuantLib orders them.
 *
 * Days and weeks compare exactly, and so do months and years. A period counted in months against
 * one counted in days is ordered only when a month's 28 to 31 days and a year's 365 or 366 settle
 * it: 1M is after 3W and before 5W, while 1M against 4W is unordered. An empty period is unordered
 * against anything but another empty period.
 */
[[nodiscard]] ORES_ANALYTICS_QUANT_EXPORT std::partial_ordering
compare_periods(date_period a, date_period b) noexcept;

} // namespace ores::analytics::quant::domain

#endif
