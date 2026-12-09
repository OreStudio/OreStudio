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
#include "ores.trading.core/service/period_date_generation.hpp"
#include "ores.analytics.quant/service/schedule_construction.hpp"
#include "ores.analytics.quant/service/unadjusted_dates.hpp"
#include <algorithm>
#include <cstdint>
#include <format>
#include <memory>
#include <stdexcept>
#include <string>
#include <utility>

namespace ores::trading::service {

namespace {

using ores::analytics::quant::domain::business_day_mask;
using ores::analytics::quant::domain::date_horizon;
using ores::analytics::quant::service::construct_schedules;
using ores::analytics::quant::service::schedule_adjustment_columns;
using ores::analytics::quant::service::schedule_date_bound;
using ores::analytics::quant::service::schedule_rule_columns;
using namespace std::chrono;

/// A calendar that stands in the place of one with no answer. No leg kept
/// names it; the engine needs a calendar at every index all the same.
business_day_mask placeholder_calendar() {
    const sys_days day{year{2000} / January / 3};
    return business_day_mask::from_words(date_horizon{day, day}, {1});
}

std::string past_horizon(sys_days effective, sys_days termination, date_horizon horizon) {
    return std::format(
        "the schedule runs from {} to {}, past the horizon of its calendar, {} to {}",
        year_month_day{effective},
        year_month_day{termination},
        year_month_day{horizon.first},
        year_month_day{horizon.last});
}

/// The rules of the legs from @p first, @p count of them.
schedule_rule_columns
part_of(const schedule_rule_columns& legs, std::size_t first, std::size_t count) {
    return {.effective = legs.effective.subspan(first, count),
            .termination = legs.termination.subspan(first, count),
            .tenor = legs.tenor.subspan(first, count),
            .rule = legs.rule.subspan(first, count),
            .end_of_month = legs.end_of_month.subspan(first, count),
            .first_date = legs.first_date.subspan(first, count),
            .next_to_last_date = legs.next_to_last_date.subspan(first, count)};
}

schedule_adjustment_columns
part_of(const schedule_adjustment_columns& legs, std::size_t first, std::size_t count) {
    return {.convention = legs.convention.subspan(first, count),
            .termination_convention = legs.termination_convention.subspan(first, count),
            .calendar = legs.calendar.subspan(first, count)};
}

} // namespace

generated_period_dates generate_period_dates(std::span<const domain::instrument_schedule> stated,
                                             const business_day_port& calendars,
                                             std::string_view actor_token) {
    generated_period_dates result;

    auto batch = map_schedule_rules(stated);
    result.refusals = batch.refusals;
    if (batch.size() == 0)
        return result;

    auto answers = calendars.of(batch.calendar_codes, actor_token);
    if (answers.size() != batch.calendar_codes.size())
        answers.assign(batch.calendar_codes.size(),
                       std::unexpected{std::string{"the calendars could not be read"}});

    const auto keep = std::make_unique<bool[]>(batch.size());
    for (std::size_t leg = 0; leg < batch.size(); ++leg) {
        const auto& answer = answers[batch.calendar[leg]];
        if (!answer) {
            result.refusals.push_back({batch.source[leg], answer.error()});
            continue;
        }
        const auto horizon = answer->days.horizon();
        if (!horizon.covers(batch.effective[leg]) || !horizon.covers(batch.termination[leg])) {
            result.refusals.push_back(
                {batch.source[leg],
                 past_horizon(batch.effective[leg], batch.termination[leg], horizon)});
            continue;
        }
        keep[leg] = true;
    }
    batch.retain(std::span<const bool>{keep.get(), batch.size()});

    std::vector<business_day_mask> masks;
    masks.reserve(answers.size());
    for (auto& answer : answers)
        masks.push_back(answer ? std::move(answer->days) : placeholder_calendar());

    const auto rules = batch.rules();
    const auto adjustments = batch.adjustments();
    const auto bound = schedule_date_bound(rules);
    result.dates.resize(bound);
    result.regular = std::make_unique<bool[]>(bound);
    result.ends.resize(batch.size());
    const std::span<bool> regular{result.regular.get(), bound};

    // Constructs the legs from first, count of them, into the columns from
    // the date offset, and answers how many dates it wrote.
    const auto construct = [&](std::size_t first, std::size_t count, std::size_t offset) {
        const auto part = part_of(rules, first, count);
        const auto room = schedule_date_bound(part);
        const auto ends = std::span<std::size_t>{result.ends}.subspan(result.source.size(), count);
        const auto written =
            construct_schedules(part,
                                part_of(adjustments, first, count),
                                masks,
                                std::span<sys_days>{result.dates}.subspan(offset, room),
                                regular.subspan(offset, room),
                                ends);
        for (auto& end : ends)
            end += offset;
        for (std::size_t leg = first; leg < first + count; ++leg) {
            result.source.push_back(batch.source[leg]);
            result.horizon.push_back(masks[batch.calendar[leg]].horizon());
            result.calendar_codes.push_back(answers[batch.calendar[leg]]->codes);
        }
        return written;
    };

    std::size_t written = 0;
    try {
        written = construct(0, batch.size(), 0);
    } catch (const std::logic_error&) {
        for (std::size_t leg = 0; leg < batch.size(); ++leg) {
            try {
                written += construct(leg, 1, written);
            } catch (const std::logic_error& e) {
                result.refusals.push_back({batch.source[leg], e.what()});
            }
        }
    }

    result.dates.resize(written);
    result.ends.resize(result.source.size());
    std::ranges::sort(result.refusals, {}, &schedule_rule_refusal::row);
    return result;
}

} // namespace ores::trading::service
