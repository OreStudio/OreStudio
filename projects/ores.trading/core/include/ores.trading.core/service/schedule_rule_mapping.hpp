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
#ifndef ORES_TRADING_CORE_SERVICE_SCHEDULE_RULE_MAPPING_HPP
#define ORES_TRADING_CORE_SERVICE_SCHEDULE_RULE_MAPPING_HPP

#include "ores.analytics.quant/domain/date_convention.hpp"
#include "ores.analytics.quant/service/schedule_construction.hpp"
#include "ores.analytics.quant/service/unadjusted_dates.hpp"
#include "ores.trading.api/domain/instrument_schedule.hpp"
#include "ores.trading.core/export.hpp"
#include <chrono>
#include <cstddef>
#include <cstdint>
#include <memory>
#include <optional>
#include <span>
#include <string>
#include <string_view>
#include <vector>

namespace ores::trading::service {

/**
 * @brief The business day convention an ORE document spells as @p text.
 *
 * The spellings are those of ORE's @c parseBusinessDayConvention. A schedule
 * row holds the spelling its document chose, so every spelling is read and
 * none is rewritten.
 *
 * @return nothing if @p text is not one of them.
 */
[[nodiscard]] ORES_TRADING_CORE_EXPORT
    std::optional<ores::analytics::quant::domain::business_day_convention>
    parse_ore_business_day_convention(std::string_view text);

/**
 * @brief The date generation rule an ORE document spells as @p text, if the
 * schedule engine generates that rule.
 *
 * @return nothing for a spelling ORE does not know, and for a rule ORE knows
 * and the engine does not generate, such as the credit rules.
 */
[[nodiscard]] ORES_TRADING_CORE_EXPORT
    std::optional<ores::analytics::quant::domain::date_generation_rule>
    parse_ore_date_generation_rule(std::string_view text);

/**
 * @brief The period an ORE document spells as @p text: a count and one of
 * the unit letters D, W, M and Y, in either case.
 *
 * @return nothing if @p text is not one count and one unit, or the count is
 * not positive. ORE also reads a sum of periods, such as 1Y6M; a schedule
 * steps by one period, so a sum is not read here.
 */
[[nodiscard]] ORES_TRADING_CORE_EXPORT std::optional<ores::analytics::quant::domain::date_period>
parse_ore_period(std::string_view text);

/**
 * @brief The flag an ORE document spells as @p text, in the spellings of
 * ORE's @c parseBool.
 */
[[nodiscard]] ORES_TRADING_CORE_EXPORT std::optional<bool> parse_ore_bool(std::string_view text);

/// The calendar code of a schedule that names no calendar: every day is a
/// business day, as ORE's @c NullCalendar has it.
inline constexpr std::string_view null_calendar_code = "NullCalendar";

/// One stated schedule the engine cannot generate, and why.
struct schedule_rule_refusal final {
    /// Which of the stated schedules handed to the mapping.
    std::size_t row{};
    std::string reason;
};

/**
 * @brief The rules of a batch of stated schedules, as the columns the
 * schedule engine reads.
 *
 * One entry per schedule the engine can generate, in the order the schedules
 * were given. The batch owns the columns, and @c rules and @c adjustments
 * view them, so the batch must outlive both views.
 */
class ORES_TRADING_CORE_EXPORT schedule_rule_batch final {
public:
    /// The columns sized for @p capacity legs and holding none.
    explicit schedule_rule_batch(std::size_t capacity);

    [[nodiscard]] std::size_t size() const noexcept {
        return source.size();
    }

    [[nodiscard]] ores::analytics::quant::service::schedule_rule_columns rules() const noexcept;
    [[nodiscard]] ores::analytics::quant::service::schedule_adjustment_columns
    adjustments() const noexcept;

    /**
     * @brief Keeps the legs @p keep names and drops the others, in place.
     *
     * @p keep holds one flag per leg. The legs kept stay in their order, and
     * @c calendar_codes and @c refusals do not change, so the calendar index
     * of a leg still names its code.
     *
     * @throws std::invalid_argument if @p keep is not one flag per leg.
     */
    void retain(std::span<const bool> keep);

    /// For each leg, which of the stated schedules it was read from.
    std::vector<std::size_t> source;
    std::vector<std::chrono::sys_days> effective;
    std::vector<std::chrono::sys_days> termination;
    std::vector<ores::analytics::quant::domain::date_period> tenor;
    std::vector<ores::analytics::quant::domain::date_generation_rule> rule;
    std::vector<std::chrono::sys_days> first_date;
    std::vector<std::chrono::sys_days> next_to_last_date;
    std::vector<ores::analytics::quant::domain::business_day_convention> convention;
    std::vector<ores::analytics::quant::domain::business_day_convention> termination_convention;
    /// For each leg, which of @c calendar_codes it is adjusted against.
    std::vector<std::uint32_t> calendar;
    /// The distinct calendar codes of the batch, in the order first met. The
    /// caller supplies the engine one calendar per code, in this order.
    std::vector<std::string> calendar_codes;
    /// The stated schedules left out of the columns.
    std::vector<schedule_rule_refusal> refusals;

    /// For each leg, whether it keeps its dates at month ends. An array of
    /// bool, because a span of bool needs bool objects and std::vector<bool>
    /// holds none.
    std::unique_ptr<bool[]> end_of_month;
};

/**
 * @brief Reads the rules of @p schedules into the columns of the engine.
 *
 * A stated schedule is read as ORE's @c makeSchedule reads it. A convention
 * that is not stated is modified following. A termination convention that is
 * not stated is the convention. A rule that is not stated is forward. A
 * schedule that names no calendar takes @c null_calendar_code. A text that
 * is present and empty is not stated. A text is read exactly as it is
 * stored, as ORE's parsers read it: no space is trimmed and no case is
 * folded. A rule of every kind needs a tenor, the zero rule included,
 * because ORE reads the tenor before it reads the rule.
 *
 * A schedule the engine cannot generate is left out and named in
 * @c refusals, and the other schedules are still read. The mapping refuses:
 * a schedule that is not of kind @c rules; one with no start date, no end
 * date or no tenor; one that does not end after it starts; a spelling ORE
 * does not know; a rule the engine does not generate; an end-of-month
 * convention; the removal of the first or the last date; and the move of the
 * end date to the previous month end.
 *
 * A calendar code is kept as the text the schedule states. The mapping does
 * not decide whether a calendar of that code exists.
 */
[[nodiscard]] ORES_TRADING_CORE_EXPORT schedule_rule_batch
map_schedule_rules(std::span<const domain::instrument_schedule> schedules);

} // namespace ores::trading::service

#endif
