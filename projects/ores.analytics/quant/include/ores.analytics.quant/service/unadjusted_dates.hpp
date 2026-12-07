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
#ifndef ORES_ANALYTICS_QUANT_SERVICE_UNADJUSTED_DATES_HPP
#define ORES_ANALYTICS_QUANT_SERVICE_UNADJUSTED_DATES_HPP

#include "ores.analytics.quant/domain/date_convention.hpp"
#include "ores.analytics.quant/service/month_shift.hpp"
#include <chrono>
#include <cstddef>
#include <iterator>
#include <span>
#include <stdexcept>
#include <string>
#include <utility>

namespace ores::analytics::quant::service {

/**
 * @brief The rules of many legs, one column per rule and one row per leg.
 *
 * A view: it owns nothing, and every column has one entry per leg at the same
 * index. This is the shape a batch arrives in from a query that selects the
 * rule columns of many trades.
 */
struct schedule_rule_columns final {
    std::span<const std::chrono::sys_days> effective;
    std::span<const std::chrono::sys_days> termination;
    std::span<const domain::date_period> tenor;
    std::span<const domain::date_generation_rule> rule;
    /// Keep the dates at month ends when the leg starts from one.
    std::span<const bool> end_of_month;

    [[nodiscard]] std::size_t size() const noexcept {
        return effective.size();
    }
};

/// Where @c generate_unadjusted_dates stopped, and how many dates it wrote.
template <typename Dates, typename Ends>
struct unadjusted_dates_result final {
    Dates dates;
    Ends ends;
    std::size_t date_count;
};

/// The longest tenor a leg may state, in its own units. No schedule states
/// one near it; the bound keeps the arithmetic on a tenor inside an @c int.
inline constexpr int max_tenor_multiplier = 100'000;

namespace detail {

[[noreturn]] inline void refuse_leg(std::size_t leg, const char* reason) {
    throw std::invalid_argument("Schedule rules of leg " + std::to_string(leg) + ": " + reason);
}

/// The candidate dates of one leg: the seed moved by a whole multiple of the
/// tenor. Each candidate is counted from the seed and never from the
/// candidate before it, so a month-counted tenor clamps once against the
/// total and a leg that starts on the 31st returns to the 31st.
class tenor_steps final {
public:
    tenor_steps(std::chrono::sys_days seed, domain::date_period tenor, bool end_of_month) noexcept
        : seed_(seed)
        , seed_date_(seed) {
        using domain::period_unit;
        switch (tenor.unit) {
            case period_unit::day:
                days_ = tenor.multiplier;
                break;
            case period_unit::week:
                days_ = 7 * tenor.multiplier;
                break;
            case period_unit::month:
                months_ = tenor.multiplier;
                break;
            case period_unit::year:
                months_ = 12 * tenor.multiplier;
                break;
            case period_unit::none:
                break;
        }
        // Only a month-counted tenor can keep a month end, and only a seed
        // on the last calendar day of its month asks for one.
        to_month_end_ = end_of_month && months_ != 0 && is_last_day_of_month(seed_date_);
    }

    [[nodiscard]] bool counts_months() const noexcept {
        return months_ != 0;
    }

    /// The seed moved by @p multiple tenors; negative counts back.
    [[nodiscard]] std::chrono::sys_days at(int multiple) const noexcept {
        if (months_ != 0)
            return std::chrono::sys_days{
                shift_months(seed_date_, multiple * months_, to_month_end_)};
        return seed_ + std::chrono::days{multiple * days_};
    }

    /// The largest multiple that stays at or after @p limit counting back
    /// from the seed, or at or before it counting on.
    [[nodiscard]] int last_multiple_within(std::chrono::sys_days limit,
                                           int direction) const noexcept {
        const auto inside = [&](int multiple) {
            const auto date = at(direction * multiple);
            return direction > 0 ? date <= limit : date >= limit;
        };
        // A month has at least 28 days, so the estimate for a month-counted
        // tenor is never too small; the loop then walks it down to the answer.
        const auto span = (direction > 0 ? limit - seed_ : seed_ - limit).count();
        auto multiple = static_cast<int>(months_ != 0 ? span / (28 * months_) + 1 : span / days_);
        while (multiple > 0 && !inside(multiple))
            --multiple;
        return multiple;
    }

private:
    std::chrono::sys_days seed_;
    std::chrono::year_month_day seed_date_;
    int days_ = 0;
    int months_ = 0;
    bool to_month_end_ = false;
};

} // namespace detail

/**
 * @brief Generates the unadjusted dates of every leg of @p legs, in leg order.
 *
 * The generation phase of QuantLib's @c Schedule, for many legs in one call.
 * No calendar is read: a date may be a weekend or a holiday, and the stage
 * that constructs a schedule adjusts it afterwards.
 *
 * Each leg's dates start at its effective date and end at its termination
 * date, in ascending order. Between them stand the dates a whole number of
 * tenors from the seed. A forward leg counts on from the effective date, so a
 * period shorter than the tenor falls last; a backward leg counts back from
 * the termination date, so it falls first. A zero rule, or a tenor of length
 * zero, yields the two end dates alone.
 *
 * With @c end_of_month set, a month- or year-counted tenor and a seed on the
 * last calendar day of its month, every generated date is the last calendar
 * day of its month. The two end dates are never moved.
 *
 * An algorithm in the form of the standard library's: it reads columns the
 * caller owns, writes through two iterators the caller owns, allocates
 * nothing, and returns where it stopped. The answer is flat. @p dates
 * receives every date of every leg, and @p ends receives one number per leg,
 * the count of dates written up to and including that leg, so leg @c i owns
 * the dates from @c ends[i-1] to @c ends[i], with zero standing before the
 * first.
 *
 * Not generated here: a stated first date or next-to-last date, and the rules
 * that name a day of the month. A date that would adjust onto its neighbour
 * is kept; the stage that constructs a schedule drops it.
 *
 * @throws std::invalid_argument naming the leg, if the columns differ in
 * length, a leg's effective date is not before its termination date, its
 * tenor has no unit, a negative length or more than @c max_tenor_multiplier
 * units, or its rule is not one of the enumeration. Every leg is checked
 * before any date is written, so a refused batch writes nothing.
 */
template <std::output_iterator<std::chrono::sys_days> Dates, std::output_iterator<std::size_t> Ends>
unadjusted_dates_result<Dates, Ends>
generate_unadjusted_dates(const schedule_rule_columns& legs, Dates dates, Ends ends) {
    using domain::date_generation_rule;

    const auto leg_count = legs.size();
    if (legs.termination.size() != leg_count || legs.tenor.size() != leg_count ||
        legs.rule.size() != leg_count || legs.end_of_month.size() != leg_count)
        throw std::invalid_argument("The columns of a batch of schedule rules differ in length");

    for (std::size_t leg = 0; leg < leg_count; ++leg) {
        const auto tenor = legs.tenor[leg];
        if (!(legs.effective[leg] < legs.termination[leg]))
            detail::refuse_leg(leg, "the effective date is not before the termination date");
        if (tenor.is_empty())
            detail::refuse_leg(leg, "the tenor has no unit");
        if (tenor.multiplier < 0)
            detail::refuse_leg(leg, "the tenor is negative");
        if (tenor.multiplier > max_tenor_multiplier)
            detail::refuse_leg(leg, "the tenor is longer than any schedule states");
        switch (legs.rule[leg]) {
            case date_generation_rule::backward:
            case date_generation_rule::forward:
            case date_generation_rule::zero:
                break;
            default:
                detail::refuse_leg(leg,
                                   "the date generation rule is not one this engine generates");
        }
    }

    std::size_t written = 0;
    const auto emit = [&](std::chrono::sys_days date) {
        *dates = date;
        ++dates;
        ++written;
    };

    for (std::size_t leg = 0; leg < leg_count; ++leg) {
        const auto effective = legs.effective[leg];
        const auto termination = legs.termination[leg];
        const auto tenor = legs.tenor[leg];

        const auto rule = tenor.multiplier == 0 ? date_generation_rule::zero : legs.rule[leg];

        switch (rule) {
            case date_generation_rule::zero:
                emit(effective);
                emit(termination);
                break;

            case date_generation_rule::forward: {
                const detail::tenor_steps steps{effective, tenor, legs.end_of_month[leg]};
                const auto count = steps.last_multiple_within(termination, +1);
                emit(effective);
                auto last = effective;
                for (int multiple = 1; multiple <= count; ++multiple) {
                    last = steps.at(multiple);
                    emit(last);
                }
                if (last != termination)
                    emit(termination);
                break;
            }

            case date_generation_rule::backward: {
                const detail::tenor_steps steps{termination, tenor, legs.end_of_month[leg]};
                const auto count = steps.last_multiple_within(effective, -1);
                if (steps.at(-count) != effective)
                    emit(effective);
                for (int multiple = count; multiple >= 1; --multiple)
                    emit(steps.at(-multiple));
                emit(termination);
                break;
            }
        }

        *ends = written;
        ++ends;
    }

    return {std::move(dates), std::move(ends), written};
}

} // namespace ores::analytics::quant::service

#endif
