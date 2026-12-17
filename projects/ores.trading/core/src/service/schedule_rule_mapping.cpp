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
#include "ores.trading.core/service/schedule_rule_mapping.hpp"
#include <algorithm>
#include <array>
#include <charconv>
#include <cstdint>
#include <expected>
#include <memory>
#include <optional>
#include <stdexcept>
#include <string>
#include <string_view>
#include <utility>

namespace ores::trading::service {

namespace {

using ores::analytics::quant::domain::business_day_convention;
using ores::analytics::quant::domain::date_generation_rule;
using ores::analytics::quant::domain::date_period;
using ores::analytics::quant::domain::period_unit;
using ores::analytics::quant::service::no_date;
using std::chrono::sys_days;

template <typename Value>
struct spelling final {
    std::string_view text;
    Value value;
};

template <typename Value, std::size_t Count>
std::optional<Value> value_of(const std::array<spelling<Value>, Count>& spellings,
                              std::string_view text) {
    const auto found = std::ranges::find(spellings, text, &spelling<Value>::text);
    if (found == spellings.end())
        return std::nullopt;
    return found->value;
}

constexpr std::array<spelling<business_day_convention>, 26> convention_spellings{{
    {"F", business_day_convention::following},
    {"Following", business_day_convention::following},
    {"FOLLOWING", business_day_convention::following},
    {"MF", business_day_convention::modified_following},
    {"ModifiedFollowing", business_day_convention::modified_following},
    {"Modified Following", business_day_convention::modified_following},
    {"MODIFIEDF", business_day_convention::modified_following},
    {"MODFOLLOWING", business_day_convention::modified_following},
    {"P", business_day_convention::preceding},
    {"Preceding", business_day_convention::preceding},
    {"PRECEDING", business_day_convention::preceding},
    {"MP", business_day_convention::modified_preceding},
    {"ModifiedPreceding", business_day_convention::modified_preceding},
    {"Modified Preceding", business_day_convention::modified_preceding},
    {"MODIFIEDP", business_day_convention::modified_preceding},
    {"U", business_day_convention::unadjusted},
    {"Unadjusted", business_day_convention::unadjusted},
    {"INDIFF", business_day_convention::unadjusted},
    {"HalfMonthModifiedFollowing", business_day_convention::half_month_modified_following},
    {"HMMF", business_day_convention::half_month_modified_following},
    {"Half Month Modified Following", business_day_convention::half_month_modified_following},
    {"HALFMONTHMF", business_day_convention::half_month_modified_following},
    {"HalfMonthMF", business_day_convention::half_month_modified_following},
    {"NEAREST", business_day_convention::nearest},
    {"NONE", business_day_convention::unadjusted},
    {"NotApplicable", business_day_convention::unadjusted},
}};

constexpr std::array<spelling<date_generation_rule>, 5> rule_spellings{{
    {"Backward", date_generation_rule::backward},
    {"Forward", date_generation_rule::forward},
    {"Zero", date_generation_rule::zero},
    {"ThirdWednesday", date_generation_rule::third_wednesday},
    {"LastWednesday", date_generation_rule::last_wednesday},
}};

constexpr std::array<spelling<bool>, 12> flag_spellings{{
    {"Y", true},
    {"YES", true},
    {"TRUE", true},
    {"True", true},
    {"true", true},
    {"1", true},
    {"N", false},
    {"NO", false},
    {"FALSE", false},
    {"False", false},
    {"false", false},
    {"0", false},
}};

/// The text of a column, or nothing when the column is null or empty: ORE
/// reads an empty element as one that is not stated.
std::optional<std::string_view> stated(const std::optional<std::string>& column) {
    if (!column || column->empty())
        return std::nullopt;
    return std::string_view{*column};
}

std::unexpected<std::string> refuse(std::string_view what, std::string_view text) {
    std::string reason{what};
    reason += " '";
    reason += text;
    reason += "'";
    return std::unexpected{std::move(reason)};
}

/// One stated schedule in the values of the engine.
struct leg_rules final {
    sys_days effective;
    sys_days termination;
    date_period tenor;
    date_generation_rule rule = date_generation_rule::forward;
    bool end_of_month = false;
    sys_days first_date = no_date;
    sys_days next_to_last_date = no_date;
    business_day_convention convention = business_day_convention::modified_following;
    business_day_convention termination_convention = business_day_convention::modified_following;
    std::string_view calendar = null_calendar_code;
};

std::expected<leg_rules, std::string> read_leg(const domain::instrument_schedule& schedule) {
    if (schedule.schedule_kind != "rules")
        return refuse("the schedule states no rule; its kind is", schedule.schedule_kind);
    if (!schedule.start_date)
        return std::unexpected{std::string{"the schedule has no start date"}};
    if (!schedule.end_date)
        return std::unexpected{std::string{"the schedule has no end date"}};

    leg_rules leg;
    leg.effective = sys_days{*schedule.start_date};
    leg.termination = sys_days{*schedule.end_date};
    if (leg.effective >= leg.termination)
        return std::unexpected{std::string{"the schedule does not end after it starts"}};

    const auto tenor = stated(schedule.tenor);
    if (!tenor)
        return std::unexpected{std::string{"the schedule has no tenor"}};
    const auto period = parse_ore_period(*tenor);
    if (!period)
        return refuse("the tenor is not one count and one unit:", *tenor);
    leg.tenor = *period;

    if (const auto text = stated(schedule.convention)) {
        const auto convention = parse_ore_business_day_convention(*text);
        if (!convention)
            return refuse("the convention is not one ORE reads:", *text);
        leg.convention = *convention;
    }
    leg.termination_convention = leg.convention;
    if (const auto text = stated(schedule.term_convention)) {
        const auto convention = parse_ore_business_day_convention(*text);
        if (!convention)
            return refuse("the termination convention is not one ORE reads:", *text);
        leg.termination_convention = *convention;
    }

    if (const auto text = stated(schedule.rule)) {
        const auto rule = parse_ore_date_generation_rule(*text);
        if (!rule)
            return refuse("the engine does not generate the rule", *text);
        leg.rule = *rule;
    }

    if (const auto text = stated(schedule.end_of_month)) {
        const auto flag = parse_ore_bool(*text);
        if (!flag)
            return refuse("the end-of-month flag is not one ORE reads:", *text);
        leg.end_of_month = *flag;
    }

    if (const auto text = stated(schedule.end_of_month_convention))
        return refuse("the engine applies no end-of-month convention; the schedule states", *text);
    if (schedule.remove_first_date.value_or(false))
        return std::unexpected{std::string{"the engine does not remove the first date"}};
    if (schedule.remove_last_date.value_or(false))
        return std::unexpected{std::string{"the engine does not remove the last date"}};
    if (const auto text = stated(schedule.adjust_end_date_to_previous_month_end)) {
        const auto flag = parse_ore_bool(*text);
        if (!flag)
            return refuse("the previous-month-end flag is not one ORE reads:", *text);
        if (*flag)
            return std::unexpected{
                std::string{"the engine does not move the end date to the previous month end"}};
    }

    if (schedule.first_date)
        leg.first_date = sys_days{*schedule.first_date};
    if (schedule.last_date)
        leg.next_to_last_date = sys_days{*schedule.last_date};
    if (const auto text = stated(schedule.calendar))
        leg.calendar = *text;
    return leg;
}

} // namespace

std::optional<business_day_convention> parse_ore_business_day_convention(std::string_view text) {
    return value_of(convention_spellings, text);
}

std::optional<date_generation_rule> parse_ore_date_generation_rule(std::string_view text) {
    return value_of(rule_spellings, text);
}

std::optional<bool> parse_ore_bool(std::string_view text) {
    return value_of(flag_spellings, text);
}

std::optional<date_period> parse_ore_period(std::string_view text) {
    if (text.size() < 2)
        return std::nullopt;

    period_unit unit = period_unit::none;
    switch (text.back()) {
        case 'D':
        case 'd':
            unit = period_unit::day;
            break;
        case 'W':
        case 'w':
            unit = period_unit::week;
            break;
        case 'M':
        case 'm':
            unit = period_unit::month;
            break;
        case 'Y':
        case 'y':
            unit = period_unit::year;
            break;
        default:
            return std::nullopt;
    }

    const auto* const first = text.data();
    const auto* const last = first + text.size() - 1;
    int count = 0;
    const auto [end, error] = std::from_chars(first, last, count);
    if (error != std::errc{} || end != last || count <= 0)
        return std::nullopt;
    return date_period{unit, count};
}

schedule_rule_batch::schedule_rule_batch(std::size_t capacity)
    : end_of_month(std::make_unique<bool[]>(capacity)) {
    source.reserve(capacity);
    effective.reserve(capacity);
    termination.reserve(capacity);
    tenor.reserve(capacity);
    rule.reserve(capacity);
    first_date.reserve(capacity);
    next_to_last_date.reserve(capacity);
    convention.reserve(capacity);
    termination_convention.reserve(capacity);
    calendar.reserve(capacity);
}

ores::analytics::quant::service::schedule_rule_columns schedule_rule_batch::rules() const noexcept {
    return {.effective = effective,
            .termination = termination,
            .tenor = tenor,
            .rule = rule,
            .end_of_month = std::span<const bool>{end_of_month.get(), size()},
            .first_date = first_date,
            .next_to_last_date = next_to_last_date};
}

ores::analytics::quant::service::schedule_adjustment_columns
schedule_rule_batch::adjustments() const noexcept {
    return {.convention = convention,
            .termination_convention = termination_convention,
            .calendar = calendar};
}

void schedule_rule_batch::retain(std::span<const bool> keep) {
    if (keep.size() != size())
        throw std::invalid_argument("A batch of schedule rules keeps one flag per leg");

    std::size_t kept = 0;
    for (std::size_t leg = 0; leg < keep.size(); ++leg) {
        if (!keep[leg])
            continue;
        source[kept] = source[leg];
        effective[kept] = effective[leg];
        termination[kept] = termination[leg];
        tenor[kept] = tenor[leg];
        rule[kept] = rule[leg];
        first_date[kept] = first_date[leg];
        next_to_last_date[kept] = next_to_last_date[leg];
        convention[kept] = convention[leg];
        termination_convention[kept] = termination_convention[leg];
        calendar[kept] = calendar[leg];
        end_of_month[kept] = end_of_month[leg];
        ++kept;
    }
    source.resize(kept);
    effective.resize(kept);
    termination.resize(kept);
    tenor.resize(kept);
    rule.resize(kept);
    first_date.resize(kept);
    next_to_last_date.resize(kept);
    convention.resize(kept);
    termination_convention.resize(kept);
    calendar.resize(kept);
}

schedule_rule_batch map_schedule_rules(std::span<const domain::instrument_schedule> schedules) {
    schedule_rule_batch batch{schedules.size()};

    for (std::size_t row = 0; row < schedules.size(); ++row) {
        const auto leg = read_leg(schedules[row]);
        if (!leg) {
            batch.refusals.push_back({row, leg.error()});
            continue;
        }

        auto code = std::ranges::find(batch.calendar_codes, leg->calendar);
        if (code == batch.calendar_codes.end())
            code = batch.calendar_codes.emplace(code, leg->calendar);

        batch.end_of_month[batch.size()] = leg->end_of_month;
        batch.source.push_back(row);
        batch.effective.push_back(leg->effective);
        batch.termination.push_back(leg->termination);
        batch.tenor.push_back(leg->tenor);
        batch.rule.push_back(leg->rule);
        batch.first_date.push_back(leg->first_date);
        batch.next_to_last_date.push_back(leg->next_to_last_date);
        batch.convention.push_back(leg->convention);
        batch.termination_convention.push_back(leg->termination_convention);
        batch.calendar.push_back(static_cast<std::uint32_t>(code - batch.calendar_codes.begin()));
    }
    return batch;
}

} // namespace ores::trading::service
