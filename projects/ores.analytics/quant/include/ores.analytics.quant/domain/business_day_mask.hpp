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
#ifndef ORES_ANALYTICS_QUANT_DOMAIN_BUSINESS_DAY_MASK_HPP
#define ORES_ANALYTICS_QUANT_DOMAIN_BUSINESS_DAY_MASK_HPP

#include "ores.analytics.quant/domain/business_day_calendar_set.hpp"
#include "ores.analytics.quant/export.hpp"
#include <chrono>
#include <cstddef>
#include <cstdint>
#include <span>
#include <stdexcept>
#include <vector>

namespace ores::analytics::quant::domain {

/// The days a mask answers for, both ends included.
struct date_horizon final {
    std::chrono::sys_days first;
    std::chrono::sys_days last;

    [[nodiscard]] constexpr bool covers(std::chrono::sys_days date) const noexcept {
        return date >= first && date <= last;
    }

    [[nodiscard]] constexpr std::size_t day_count() const noexcept {
        return static_cast<std::size_t>((last - first).count()) + 1;
    }

    friend constexpr bool operator==(const date_horizon&, const date_horizon&) = default;
};

/// A date, or a roll from a date, that leaves the horizon a mask was built
/// over. The mask holds no answer there, and a guessed answer would date a
/// trade wrongly without a sign, so the question is refused and the horizon
/// is named.
class ORES_ANALYTICS_QUANT_EXPORT horizon_exceeded final : public std::out_of_range {
public:
    horizon_exceeded(std::chrono::sys_days date, date_horizon horizon);

    [[nodiscard]] std::chrono::sys_days date() const noexcept {
        return date_;
    }

    [[nodiscard]] date_horizon horizon() const noexcept {
        return horizon_;
    }

private:
    std::chrono::sys_days date_;
    date_horizon horizon_;
};

/**
 * @brief One calendar as one bit per day over a horizon: a set bit is a
 * business day.
 *
 * The second form of a calendar in a @c business_day_calendar_set. The set
 * keeps holidays as they arrive, sorted, and answers a date by a search; the
 * mask is built from it once and answers a date by a bit test, and the next or
 * the previous business day by a scan of whole words. It is the form a batch
 * of dates is adjusted against.
 *
 * A joint calendar is the intersection of its members: a day is a business
 * day only when every member is open. @c joint computes it once, as one AND
 * per word, and the result is a mask like any other.
 */
class ORES_ANALYTICS_QUANT_EXPORT business_day_mask final {
public:
    /**
     * @brief The mask of one calendar of @p calendars over @p horizon.
     *
     * @throws std::out_of_range if @p calendar_index is not one of
     * @p calendars.
     * @throws std::invalid_argument if @p horizon ends before it starts.
     */
    [[nodiscard]] static business_day_mask from_calendar(const business_day_calendar_set& calendars,
                                                         std::size_t calendar_index,
                                                         date_horizon horizon);

    /**
     * @brief The intersection of @p members.
     *
     * @throws std::invalid_argument if @p members is empty or its masks do
     * not share one horizon.
     */
    [[nodiscard]] static business_day_mask joint(std::span<const business_day_mask> members);

    /**
     * @brief The mask that holds @p words over @p horizon: the inverse of
     * @c words, for a mask that crossed a wire or a store.
     *
     * @throws std::invalid_argument if @p horizon ends before it starts, if
     * @p words is not the count of words the horizon needs, or if a bit past
     * the last day of the horizon is set.
     */
    [[nodiscard]] static business_day_mask from_words(date_horizon horizon,
                                                      std::vector<std::uint64_t> words);

    [[nodiscard]] date_horizon horizon() const noexcept {
        return horizon_;
    }

    /// The bits, day @c horizon().first in bit zero of the first word. Bits
    /// past the horizon's last day are zero.
    [[nodiscard]] std::span<const std::uint64_t> words() const noexcept {
        return words_;
    }

    /// @throws horizon_exceeded if @p date is outside the horizon.
    [[nodiscard]] bool is_business_day(std::chrono::sys_days date) const {
        const auto bit = offset_of(date);
        return (words_[bit / word_bits] >> (bit % word_bits)) & 1U;
    }

    /// The first business day at or after @p date.
    ///
    /// @throws horizon_exceeded if @p date is outside the horizon or no
    /// business day follows it inside the horizon.
    [[nodiscard]] std::chrono::sys_days next_business_day(std::chrono::sys_days date) const;

    /// The last business day at or before @p date.
    ///
    /// @throws horizon_exceeded if @p date is outside the horizon or no
    /// business day precedes it inside the horizon.
    [[nodiscard]] std::chrono::sys_days previous_business_day(std::chrono::sys_days date) const;

private:
    static constexpr std::size_t word_bits = 64;

    business_day_mask(date_horizon horizon, std::vector<std::uint64_t> words)
        : horizon_(horizon)
        , words_(std::move(words)) {}

    [[nodiscard]] std::size_t offset_of(std::chrono::sys_days date) const {
        if (!horizon_.covers(date))
            throw horizon_exceeded(date, horizon_);
        return static_cast<std::size_t>((date - horizon_.first).count());
    }

    date_horizon horizon_;
    std::vector<std::uint64_t> words_;
};

} // namespace ores::analytics::quant::domain

#endif
