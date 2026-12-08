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
#include "ores.analytics.quant/domain/business_day_mask.hpp"
#include <algorithm>
#include <bit>
#include <format>
#include <string>

namespace ores::analytics::quant::domain {

using namespace std::chrono;

namespace {

std::string describe(sys_days date, date_horizon horizon) {
    return std::format("The date {} is outside the calendar horizon {} to {}",
                       year_month_day{date},
                       year_month_day{horizon.first},
                       year_month_day{horizon.last});
}

} // namespace

horizon_exceeded::horizon_exceeded(sys_days date, date_horizon horizon)
    : std::out_of_range(describe(date, horizon))
    , date_(date)
    , horizon_(horizon) {}

business_day_mask business_day_mask::from_calendar(const business_day_calendar_set& calendars,
                                                   std::size_t calendar_index,
                                                   date_horizon horizon) {
    if (calendar_index >= calendars.calendar_count()) {
        throw std::out_of_range("Calendar index " + std::to_string(calendar_index) +
                                " is not one of the " + std::to_string(calendars.calendar_count()) +
                                " in the set");
    }
    if (horizon.last < horizon.first)
        throw std::invalid_argument("A calendar horizon cannot end before it starts");

    const auto day_count = horizon.day_count();
    std::vector<std::uint64_t> words((day_count + word_bits - 1) / word_bits, 0);

    const auto weekend = calendars.weekend_mask(calendar_index);
    auto weekday_encoding = weekday{horizon.first}.c_encoding();
    for (std::size_t bit = 0; bit < day_count; ++bit) {
        if (!weekend.test(weekday_encoding))
            words[bit / word_bits] |= std::uint64_t{1} << (bit % word_bits);
        weekday_encoding = (weekday_encoding + 1) % 7;
    }

    const auto holidays = calendars.holidays(calendar_index);
    const auto from = std::ranges::lower_bound(holidays, year_month_day{horizon.first});
    for (auto it = from; it != holidays.end(); ++it) {
        const sys_days holiday{*it};
        if (holiday > horizon.last)
            break;
        const auto bit = static_cast<std::size_t>((holiday - horizon.first).count());
        words[bit / word_bits] &= ~(std::uint64_t{1} << (bit % word_bits));
    }

    return business_day_mask{horizon, std::move(words)};
}

business_day_mask business_day_mask::joint(std::span<const business_day_mask> members) {
    if (members.empty())
        throw std::invalid_argument("A joint calendar needs at least one member");

    const auto horizon = members.front().horizon_;
    auto words = members.front().words_;
    for (const auto& member : members.subspan(1)) {
        if (member.horizon_ != horizon)
            throw std::invalid_argument("The members of a joint calendar must share one horizon");
        for (std::size_t i = 0; i < words.size(); ++i)
            words[i] &= member.words_[i];
    }
    return business_day_mask{horizon, std::move(words)};
}

business_day_mask business_day_mask::from_words(date_horizon horizon,
                                                std::vector<std::uint64_t> words) {
    if (horizon.last < horizon.first)
        throw std::invalid_argument("A calendar horizon cannot end before it starts");

    const auto day_count = horizon.day_count();
    if (words.size() != (day_count + word_bits - 1) / word_bits)
        throw std::invalid_argument("The words of a calendar mask do not fit its horizon");
    if (const auto used = day_count % word_bits; used != 0 && (words.back() >> used) != 0)
        throw std::invalid_argument("A calendar mask has a day past its horizon");

    return business_day_mask{horizon, std::move(words)};
}

sys_days business_day_mask::next_business_day(sys_days date) const {
    const auto bit = offset_of(date);
    auto word = bit / word_bits;

    // Shifting drops the days before the date, so the lowest set bit left is
    // the first business day at or after it.
    if (const auto rest = words_[word] >> (bit % word_bits); rest != 0)
        return date + days{std::countr_zero(rest)};

    for (++word; word < words_.size(); ++word) {
        if (words_[word] != 0) {
            const auto found =
                word * word_bits + static_cast<std::size_t>(std::countr_zero(words_[word]));
            return horizon_.first + days{static_cast<std::int64_t>(found)};
        }
    }
    throw horizon_exceeded(date, horizon_);
}

sys_days business_day_mask::previous_business_day(sys_days date) const {
    const auto bit = offset_of(date);
    auto word = bit / word_bits;

    // The mask keeps the date's own bit and every bit below it.
    const auto keep = ~std::uint64_t{0} >> (word_bits - 1 - bit % word_bits);
    if (const auto rest = words_[word] & keep; rest != 0) {
        const auto found =
            word * word_bits + (word_bits - 1 - static_cast<std::size_t>(std::countl_zero(rest)));
        return horizon_.first + days{static_cast<std::int64_t>(found)};
    }

    while (word > 0) {
        --word;
        if (words_[word] != 0) {
            const auto found =
                word * word_bits +
                (word_bits - 1 - static_cast<std::size_t>(std::countl_zero(words_[word])));
            return horizon_.first + days{static_cast<std::int64_t>(found)};
        }
    }
    throw horizon_exceeded(date, horizon_);
}

} // namespace ores::analytics::quant::domain
