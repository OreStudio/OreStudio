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
#include <algorithm>
#include <chrono>
#include <cstddef>
#include <iterator>
#include <span>
#include <stdexcept>
#include <string>
#include <utility>

namespace ores::analytics::quant::service {

/// The entry of a stub column for a leg that states no such date.
inline constexpr std::chrono::sys_days no_date = std::chrono::sys_days::min();

/**
 * @brief The rules of many legs, one column per rule and one row per leg.
 *
 * A view: it owns nothing, and every column has one entry per leg at the same
 * index. This is the shape a batch arrives in from a query that selects the
 * rule columns of many trades.
 *
 * The two stub columns may be empty, which states that no leg has such a
 * date. A column that is not empty holds @c no_date for a leg without one.
 */
struct schedule_rule_columns final {
    std::span<const std::chrono::sys_days> effective;
    std::span<const std::chrono::sys_days> termination;
    std::span<const domain::date_period> tenor;
    std::span<const domain::date_generation_rule> rule;
    /// Keep the dates at month ends when the leg starts from one.
    std::span<const bool> end_of_month;
    /// The end of a first period that is not one tenor long.
    std::span<const std::chrono::sys_days> first_date;
    /// The start of a last period that is not one tenor long.
    std::span<const std::chrono::sys_days> next_to_last_date;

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

/// Whether @p rule moves each date between the ends of a leg onto a weekday
/// of its month.
[[nodiscard]] constexpr bool names_a_weekday(domain::date_generation_rule rule) noexcept {
    return rule == domain::date_generation_rule::third_wednesday ||
           rule == domain::date_generation_rule::last_wednesday;
}

/// Whether @p rule counts its dates on from the effective date. Every rule
/// but the backward one does: the rules that name a weekday generate as the
/// forward rule, and the zero rule generates no date to count.
[[nodiscard]] constexpr bool counts_on(domain::date_generation_rule rule) noexcept {
    return rule != domain::date_generation_rule::backward;
}

/// The Wednesday that @p rule names, in the month of @p date.
[[nodiscard]] inline std::chrono::sys_days wednesday_of(domain::date_generation_rule rule,
                                                        std::chrono::sys_days date) noexcept {
    const std::chrono::year_month_day ymd{date};
    const auto month = ymd.year() / ymd.month();
    if (rule == domain::date_generation_rule::third_wednesday)
        return std::chrono::sys_days{month / std::chrono::Wednesday[3]};
    return std::chrono::sys_days{month / std::chrono::Wednesday[std::chrono::last]};
}

/// Moves the dates between the two ends of one leg, which stand in order in
/// [@p first, @p last), onto the weekday its rule names. The ends stay.
template <std::bidirectional_iterator Dates>
void move_to_weekdays(domain::date_generation_rule rule, Dates first, Dates last) {
    if (!names_a_weekday(rule) || first == last)
        return;
    --last;
    if (first == last)
        return;
    for (++first; first != last; ++first)
        *first = wednesday_of(rule, *first);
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

    /// The seed moved by @p multiple tenors; negative counts back.
    [[nodiscard]] std::chrono::sys_days at(int multiple) const noexcept {
        if (months_ != 0)
            return std::chrono::sys_days{
                shift_months(seed_date_, multiple * months_, to_month_end_)};
        return seed_ + std::chrono::days{multiple * days_};
    }

private:
    std::chrono::sys_days seed_;
    std::chrono::year_month_day seed_date_;
    int days_ = 0;
    int months_ = 0;
    bool to_month_end_ = false;
};

/// The rules of one leg, gathered from the columns. A stub that falls on the
/// end it stands beside states nothing and is read as absent, and a tenor of
/// length zero selects the zero rule.
struct leg_rules final {
    std::chrono::sys_days effective;
    std::chrono::sys_days termination;
    std::chrono::sys_days first_date = no_date;
    std::chrono::sys_days next_to_last_date = no_date;
    domain::date_period tenor;
    domain::date_generation_rule rule = domain::date_generation_rule::zero;
    bool end_of_month = false;
    domain::business_day_convention convention = domain::business_day_convention::unadjusted;
    domain::business_day_convention termination_convention =
        domain::business_day_convention::unadjusted;

    /// Whether the month-end flag can act: only a tenor counted in months or
    /// years keeps a month end.
    [[nodiscard]] bool keeps_month_end() const noexcept {
        return end_of_month && tenor.multiplier > 0 &&
               (tenor.unit == domain::period_unit::month ||
                tenor.unit == domain::period_unit::year);
    }

    /// The date the candidates are counted from.
    [[nodiscard]] std::chrono::sys_days seed() const noexcept {
        if (counts_on(rule))
            return first_date != no_date ? first_date : effective;
        return next_to_last_date != no_date ? next_to_last_date : termination;
    }
};

[[nodiscard]] inline leg_rules leg_at(const schedule_rule_columns& legs, std::size_t leg) noexcept {
    leg_rules r;
    r.effective = legs.effective[leg];
    r.termination = legs.termination[leg];
    r.tenor = legs.tenor[leg];
    r.rule = r.tenor.multiplier == 0 ? domain::date_generation_rule::zero : legs.rule[leg];
    r.end_of_month = legs.end_of_month[leg];
    if (!legs.first_date.empty() && legs.first_date[leg] != r.effective)
        r.first_date = legs.first_date[leg];
    if (!legs.next_to_last_date.empty() && legs.next_to_last_date[leg] != r.termination)
        r.next_to_last_date = legs.next_to_last_date[leg];
    return r;
}

/// Refuses a batch whose rules state no schedule. Every leg is checked, so a
/// caller that then writes dates writes all of them or none.
inline void check_schedule_rules(const schedule_rule_columns& legs) {
    using domain::date_generation_rule;

    const auto leg_count = legs.size();
    const auto aligned = [&](std::size_t size) {
        return size == leg_count;
    };
    const auto absent_or_aligned = [&](std::size_t size) {
        return size == 0 || size == leg_count;
    };
    if (!aligned(legs.termination.size()) || !aligned(legs.tenor.size()) ||
        !aligned(legs.rule.size()) || !aligned(legs.end_of_month.size()) ||
        !absent_or_aligned(legs.first_date.size()) ||
        !absent_or_aligned(legs.next_to_last_date.size()))
        throw std::invalid_argument("The columns of a batch of schedule rules differ in length");

    for (std::size_t leg = 0; leg < leg_count; ++leg) {
        const auto tenor = legs.tenor[leg];
        if (!(legs.effective[leg] < legs.termination[leg]))
            refuse_leg(leg, "the effective date is not before the termination date");
        if (tenor.is_empty())
            refuse_leg(leg, "the tenor has no unit");
        if (tenor.multiplier < 0)
            refuse_leg(leg, "the tenor is negative");
        if (tenor.multiplier > max_tenor_multiplier)
            refuse_leg(leg, "the tenor is longer than any schedule states");
        switch (legs.rule[leg]) {
            case date_generation_rule::backward:
            case date_generation_rule::forward:
            case date_generation_rule::zero:
            case date_generation_rule::third_wednesday:
            case date_generation_rule::last_wednesday:
                break;
            default:
                refuse_leg(leg, "the date generation rule is not one this engine generates");
        }

        const auto rules = leg_at(legs, leg);
        const bool zero = rules.rule == date_generation_rule::zero;
        const bool last_wednesday = rules.rule == date_generation_rule::last_wednesday;
        const bool third_wednesday = rules.rule == date_generation_rule::third_wednesday;
        if (names_a_weekday(rules.rule) && rules.end_of_month)
            refuse_leg(leg, "a rule that names a weekday keeps no month end");
        // QuantLib accepts a shorter tenor and then answers dates that
        // repeat and that are out of order, because two candidates of one
        // month move to one Wednesday.
        if (names_a_weekday(rules.rule) && tenor.unit != domain::period_unit::month &&
            tenor.unit != domain::period_unit::year)
            refuse_leg(leg, "a rule that names a weekday needs a tenor of months or years");
        if (rules.first_date != no_date) {
            if (zero)
                refuse_leg(leg, "a zero rule takes no first date");
            if (last_wednesday)
                refuse_leg(leg, "a last Wednesday rule takes no first date");
            if (third_wednesday && wednesday_of(rules.rule, rules.first_date) != rules.first_date)
                refuse_leg(leg, "the first date is not a third Wednesday");
            if (!(rules.first_date > rules.effective && rules.first_date <= rules.termination))
                refuse_leg(leg, "the first date is outside the leg");
        }
        if (rules.next_to_last_date != no_date) {
            if (zero)
                refuse_leg(leg, "a zero rule takes no next-to-last date");
            if (last_wednesday)
                refuse_leg(leg, "a last Wednesday rule takes no next-to-last date");
            if (third_wednesday &&
                wednesday_of(rules.rule, rules.next_to_last_date) != rules.next_to_last_date)
                refuse_leg(leg, "the next-to-last date is not a third Wednesday");
            if (!(rules.next_to_last_date >= rules.effective &&
                  rules.next_to_last_date < rules.termination))
                refuse_leg(leg, "the next-to-last date is outside the leg");
        }
    }
}

/**
 * @brief The generation phase of QuantLib's @c Schedule for one leg.
 *
 * Dates leave in the order generation makes them: a forward leg from its
 * effective date on, a backward leg from its termination date back. The
 * caller turns a backward leg round.
 *
 * A candidate that adjusts to the day the last kept date adjusts to is
 * dropped, so a roll never yields the same day twice. The test is sequential:
 * each candidate is compared with the last date kept and not with the last
 * candidate.
 *
 * @param adjust @c adjust(date, convention): the date moved onto a business
 * day. A calendar with no holidays is the identity.
 * @param emit @c emit(date, regular): one kept date, and whether the period
 * between it and the date kept before it is one tenor long. The flag of the
 * first date states nothing.
 */
template <typename Adjust, typename Emit>
void generate_leg(const leg_rules& leg, Adjust&& adjust, Emit&& emit) {
    using domain::date_generation_rule;

    if (leg.rule == date_generation_rule::zero) {
        emit(leg.effective, true);
        emit(leg.termination, true);
        return;
    }

    const bool forward = counts_on(leg.rule);
    const int direction = forward ? 1 : -1;
    const auto start = forward ? leg.effective : leg.termination;
    const auto finish = forward ? leg.termination : leg.effective;
    const auto near_stub = forward ? leg.first_date : leg.next_to_last_date;
    const auto far_stub = forward ? leg.next_to_last_date : leg.first_date;
    const auto finish_convention = forward ? leg.termination_convention : leg.convention;

    const auto one_tenor_from = [&](std::chrono::sys_days from) {
        return tenor_steps{from, leg.tenor, leg.end_of_month}.at(direction);
    };

    auto back = start;
    auto back_adjusted = adjust(start, leg.convention);
    const auto keep = [&](std::chrono::sys_days date, bool regular) {
        emit(date, regular);
        back = date;
        back_adjusted = adjust(date, leg.convention);
    };

    emit(start, true);
    if (near_stub != no_date)
        keep(near_stub, one_tenor_from(start) == near_stub);

    const auto exit = far_stub != no_date ? far_stub : finish;
    const tenor_steps steps{leg.seed(), leg.tenor, leg.end_of_month};
    for (int multiple = 1;; ++multiple) {
        const auto candidate = steps.at(direction * multiple);
        if (forward ? candidate > exit : candidate < exit)
            break;
        if (adjust(candidate, leg.convention) != back_adjusted)
            keep(candidate, true);
    }

    if (far_stub != no_date && adjust(far_stub, leg.convention) != back_adjusted)
        keep(far_stub, one_tenor_from(back) == far_stub);

    // QuantLib marks the last period of a forward leg irregular whenever the
    // termination date is added here, and measures the first period of a
    // backward leg.
    if (adjust(back, finish_convention) != adjust(finish, finish_convention))
        emit(finish, !forward && one_tenor_from(back) == finish);
}

} // namespace detail

/**
 * @brief An upper bound on the dates the legs of @p legs generate, for a
 * caller that sizes its storage before a call.
 *
 * A month has at least 28 days, so the bound is never too small. It exceeds
 * the true count by about a tenth for a month-counted tenor.
 */
[[nodiscard]] inline std::size_t schedule_date_bound(const schedule_rule_columns& legs) noexcept {
    using domain::period_unit;

    std::size_t bound = 0;
    for (std::size_t leg = 0; leg < legs.size(); ++leg) {
        // The two end dates, the two stubs, and one to spare.
        bound += 5;
        const auto tenor = leg < legs.tenor.size() ? legs.tenor[leg] : domain::date_period{};
        if (tenor.multiplier <= 0 || tenor.multiplier > max_tenor_multiplier ||
            leg >= legs.termination.size())
            continue;
        long days_per_unit = 0;
        switch (tenor.unit) {
            case period_unit::day:
                days_per_unit = 1;
                break;
            case period_unit::week:
                days_per_unit = 7;
                break;
            case period_unit::month:
                days_per_unit = 28;
                break;
            case period_unit::year:
                days_per_unit = 336;
                break;
            case period_unit::none:
                continue;
        }
        const auto span = (legs.termination[leg] - legs.effective[leg]).count();
        if (span > 0)
            bound += static_cast<std::size_t>(span / (days_per_unit * tenor.multiplier));
    }
    return bound;
}

/**
 * @brief Generates the unadjusted dates of every leg of @p legs, in leg order.
 *
 * The generation phase of QuantLib's @c Schedule, for many legs in one call
 * and on a calendar with no holidays. A date may be a weekend or a holiday;
 * @c construct_schedules is the form that reads a calendar.
 *
 * Each leg's dates start at its effective date and end at its termination
 * date, in ascending order. Between them stand the dates a whole number of
 * tenors from the seed. A forward leg counts on from the effective date, so a
 * period shorter than the tenor falls last; a backward leg counts back from
 * the termination date, so it falls first. A stated first date or
 * next-to-last date is kept as it is and becomes the seed on its side. A
 * zero rule, or a tenor of length zero, yields the two end dates alone.
 *
 * A rule that names a weekday counts on as the forward rule does. Each date
 * between the two ends is then moved to that weekday of its month, so a
 * date can come to stand on or past the end beside it.
 *
 * With @c end_of_month set, a month- or year-counted tenor and a seed on the
 * last calendar day of its month, every generated date is the last calendar
 * day of its month. The end dates and the stubs are never moved.
 *
 * An algorithm in the form of the standard library's: it reads columns the
 * caller owns, writes into storage the caller owns, allocates nothing, and
 * returns where it stopped. The answer is flat. @p dates receives every date
 * of every leg, and @p ends receives one number per leg, the count of dates
 * written up to and including that leg, so leg @c i owns the dates from
 * @c ends[i-1] to @c ends[i], with zero standing before the first.
 *
 * @p dates must have room for @c schedule_date_bound(legs) dates. It is an
 * iterator into storage and not an inserter, because a backward leg is
 * generated from its end and then turned round in place.
 *
 * @throws std::invalid_argument naming the leg, if the columns differ in
 * length, a leg's effective date is not before its termination date, its
 * tenor has no unit, a negative length or more than @c max_tenor_multiplier
 * units, its rule is not one of the enumeration, a stub is outside the leg
 * or stated on a zero rule, or a rule that names a weekday keeps a month
 * end, has a tenor counted in days or weeks, states a stub that is not a third Wednesday, or is the
 * last Wednesday rule with a stub. Every leg is checked before any date is written, so a refused
 * batch writes nothing.
 */
template <std::bidirectional_iterator Dates, std::output_iterator<std::size_t> Ends>
    requires std::indirectly_writable<Dates, std::chrono::sys_days> && std::permutable<Dates>
unadjusted_dates_result<Dates, Ends>
generate_unadjusted_dates(const schedule_rule_columns& legs, Dates dates, Ends ends) {
    detail::check_schedule_rules(legs);

    std::size_t written = 0;
    const auto unadjusted = [](std::chrono::sys_days date, domain::business_day_convention) {
        return date;
    };
    const auto emit = [&](std::chrono::sys_days date, bool) {
        *dates = date;
        ++dates;
        ++written;
    };

    for (std::size_t leg = 0; leg < legs.size(); ++leg) {
        const auto rules = detail::leg_at(legs, leg);
        const auto first = dates;
        detail::generate_leg(rules, unadjusted, emit);
        if (rules.rule == domain::date_generation_rule::backward)
            std::reverse(first, dates);
        detail::move_to_weekdays(rules.rule, first, dates);

        *ends = written;
        ++ends;
    }

    return {std::move(dates), std::move(ends), written};
}

} // namespace ores::analytics::quant::service

#endif
