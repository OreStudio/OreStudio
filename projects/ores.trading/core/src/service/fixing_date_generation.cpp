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
#include "ores.trading.core/service/fixing_date_generation.hpp"
#include "ores.analytics.quant/service/fixing_dates.hpp"
#include <algorithm>
#include <cstdint>
#include <iterator>
#include <memory>
#include <stdexcept>
#include <string>
#include <unordered_map>
#include <utility>

namespace ores::trading::service {

namespace {

using ores::analytics::quant::domain::business_day_convention;
using ores::analytics::quant::domain::business_day_mask;
using ores::analytics::quant::domain::date_horizon;
using ores::analytics::quant::domain::fixing_observation;
using ores::analytics::quant::service::derive_fixing_dates;
using ores::analytics::quant::service::fixing_rule_columns;
using ores::analytics::quant::service::max_fixing_lag_days;
using namespace std::chrono;

/// The position of @p text in @p distinct, added when it is new.
std::uint32_t position_of(const std::string& text,
                          std::vector<std::string>& distinct,
                          std::unordered_map<std::string, std::uint32_t>& known) {
    const auto [found, added] =
        known.try_emplace(text, static_cast<std::uint32_t>(distinct.size()));
    if (added)
        distinct.push_back(text);
    return found->second;
}

/// The rules of the legs kept, one entry per leg, as the engine reads them.
struct fixing_rule_batch final {
    std::vector<std::size_t> source;
    std::vector<fixing_observation> observation;
    std::vector<int> lag_days;
    std::vector<business_day_convention> convention;
    std::unique_ptr<bool[]> in_arrears;
    std::vector<std::uint32_t> calendar;
    std::vector<sys_days> schedule_dates;
    std::vector<std::size_t> schedule_ends;

    [[nodiscard]] std::size_t size() const {
        return source.size();
    }
};

/// The rule of a leg, or the reason the leg has none.
struct fixing_rule final {
    fixing_observation observation{};
    int lag_days{};
    bool in_arrears{};
    std::string calendar;
};

std::expected<fixing_rule, std::string> rule_of(const domain::swap_leg& leg,
                                                const index_convention_port::answer& index) {
    if (!index)
        return std::unexpected{index.error()};

    fixing_rule rule;
    rule.observation = index->observation;
    if (rule.observation == fixing_observation::daily) {
        if (leg.lookback || leg.rate_cutoff)
            return std::unexpected{std::string{
                "the leg states a lookback or a rate cutoff, which is not derived yet"}};
    } else {
        rule.lag_days = leg.fixing_days.value_or(index->fixing_days);
        rule.in_arrears = leg.is_in_arrears.value_or(false);
    }
    if (rule.lag_days < 0 || rule.lag_days > max_fixing_lag_days)
        return std::unexpected{"the leg fixes " + std::to_string(rule.lag_days) +
                               " days before its period, and the engine takes 0 to " +
                               std::to_string(max_fixing_lag_days)};

    rule.calendar = leg.fixing_calendar && !leg.fixing_calendar->empty() ? *leg.fixing_calendar :
                                                                           index->fixing_calendar;
    if (rule.calendar.empty())
        return std::unexpected{
            std::string{"neither the leg nor its index states a fixing calendar"}};
    return rule;
}

} // namespace

generated_fixing_dates generate_fixing_dates(const generated_period_dates& periods,
                                             std::span<const domain::swap_leg* const> legs,
                                             const index_convention_port& indexes,
                                             const business_day_port& calendars,
                                             std::string_view actor_token) {
    if (legs.size() != periods.source.size())
        throw std::invalid_argument("generate_fixing_dates: " + std::to_string(legs.size()) +
                                    " legs for " + std::to_string(periods.source.size()) +
                                    " period schedules");
    generated_fixing_dates result;

    std::vector<std::string> addresses;
    std::unordered_map<std::string, std::uint32_t> known_addresses;
    std::vector<std::pair<std::size_t, std::uint32_t>> floating;
    for (std::size_t row = 0; row < legs.size(); ++row) {
        if (legs[row])
            floating.emplace_back(
                row, position_of(legs[row]->floating_index_code, addresses, known_addresses));
    }
    if (floating.empty())
        return result;

    auto conventions = indexes.of(addresses, actor_token);
    if (conventions.size() != addresses.size())
        conventions.assign(addresses.size(),
                           std::unexpected{std::string{"the index conventions could not be read"}});

    std::vector<std::string> expressions;
    std::unordered_map<std::string, std::uint32_t> known_expressions;
    std::vector<std::pair<std::size_t, fixing_rule>> ruled;
    std::vector<std::uint32_t> ruled_calendar;
    for (const auto& [row, address] : floating) {
        auto rule = rule_of(*legs[row], conventions[address]);
        if (!rule) {
            result.refusals.push_back({row, std::move(rule.error())});
            continue;
        }
        ruled_calendar.push_back(position_of(rule->calendar, expressions, known_expressions));
        ruled.emplace_back(row, std::move(*rule));
    }

    auto answers = calendars.of(expressions, actor_token);
    if (answers.size() != expressions.size())
        answers.assign(expressions.size(),
                       std::unexpected{std::string{"the calendars could not be read"}});

    // The masks the engine indexes: one per calendar that has an answer.
    std::vector<business_day_mask> masks;
    std::vector<std::vector<std::string>> codes;
    std::vector<std::uint32_t> mask_of(expressions.size());
    for (std::size_t i = 0; i < answers.size(); ++i) {
        if (!answers[i])
            continue;
        mask_of[i] = static_cast<std::uint32_t>(masks.size());
        masks.push_back(std::move(answers[i]->days));
        codes.push_back(std::move(answers[i]->codes));
    }

    fixing_rule_batch batch;
    batch.in_arrears = std::make_unique<bool[]>(ruled.size());
    for (std::size_t i = 0; i < ruled.size(); ++i) {
        const auto& [row, rule] = ruled[i];
        const auto& answer = answers[ruled_calendar[i]];
        if (!answer) {
            result.refusals.push_back({row, answer.error()});
            continue;
        }
        const auto daily = rule.observation == fixing_observation::daily;
        batch.in_arrears[batch.size()] = rule.in_arrears;
        batch.source.push_back(row);
        batch.observation.push_back(rule.observation);
        batch.lag_days.push_back(rule.lag_days);
        batch.convention.push_back(daily ? business_day_convention::following :
                                           business_day_convention::preceding);
        batch.calendar.push_back(mask_of[ruled_calendar[i]]);

        const auto begin = row == 0 ? 0 : periods.ends[row - 1];
        batch.schedule_dates.insert(batch.schedule_dates.end(),
                                    periods.dates.begin() + static_cast<std::ptrdiff_t>(begin),
                                    periods.dates.begin() +
                                        static_cast<std::ptrdiff_t>(periods.ends[row]));
        batch.schedule_ends.push_back(batch.schedule_dates.size());
    }

    // Derives the legs from first, count of them, and appends their dates.
    // What a refused call wrote is dropped with its storage.
    const auto derive = [&](std::size_t first, std::size_t count) {
        const auto date_begin = first == 0 ? 0 : batch.schedule_ends[first - 1];
        const auto date_end = batch.schedule_ends[first + count - 1];
        std::vector<std::size_t> schedule_ends(count);
        for (std::size_t i = 0; i < count; ++i)
            schedule_ends[i] = batch.schedule_ends[first + i] - date_begin;

        const fixing_rule_columns rules{
            .observation = std::span{batch.observation}.subspan(first, count),
            .lag_days = std::span{batch.lag_days}.subspan(first, count),
            .convention = std::span{batch.convention}.subspan(first, count),
            .in_arrears = std::span<const bool>{batch.in_arrears.get() + first, count},
            .calendar = std::span{batch.calendar}.subspan(first, count)};

        std::vector<sys_days> dates;
        std::vector<std::size_t> ends;
        derive_fixing_dates(
            std::span{batch.schedule_dates}.subspan(date_begin, date_end - date_begin),
            schedule_ends,
            rules,
            masks,
            std::back_inserter(dates),
            std::back_inserter(ends));

        const auto offset = result.dates.size();
        result.dates.insert(result.dates.end(), dates.begin(), dates.end());
        for (std::size_t i = 0; i < count; ++i) {
            result.ends.push_back(ends[i] + offset);
            result.source.push_back(batch.source[first + i]);
            result.horizon.push_back(masks[batch.calendar[first + i]].horizon());
            result.calendar_codes.push_back(codes[batch.calendar[first + i]]);
        }
    };

    if (batch.size() != 0) {
        try {
            derive(0, batch.size());
        } catch (const std::logic_error&) {
            for (std::size_t leg = 0; leg < batch.size(); ++leg) {
                try {
                    derive(leg, 1);
                } catch (const std::logic_error& e) {
                    result.refusals.push_back({batch.source[leg], e.what()});
                }
            }
        }
    }

    std::ranges::sort(result.refusals, {}, &schedule_rule_refusal::row);
    return result;
}

} // namespace ores::trading::service
