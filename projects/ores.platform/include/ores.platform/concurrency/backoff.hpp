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
 * FOR A PARTICULAR PURPOSE. See the GNU General Public License for more details.
 *
 * You should have received a copy of the GNU General Public License along with
 * this program; if not, write to the Free Software Foundation, Inc., 51
 * Franklin Street, Fifth Floor, Boston, MA 02110-1301, USA.
 *
 */
#ifndef ORES_PLATFORM_CONCURRENCY_BACKOFF_HPP
#define ORES_PLATFORM_CONCURRENCY_BACKOFF_HPP

#include <algorithm>
#include <chrono>
#include <cstddef>

namespace ores::platform::concurrency {

/**
 * @brief The wait before the next attempt of an operation that has failed @e n times.
 *
 * The rule is the one exponential backoff states: the first wait is the one a caller sets, each
 * failure after it doubles the wait, and no wait exceeds the ceiling. The doubling is what stops
 * a failing service being asked at the rate of its own failures, and the ceiling is what lets a
 * caller notice a recovery.
 *
 * No jitter is added. Jitter spreads a herd that fails together, and the callers here are one
 * process asking for its sources in a fixed rotation, so there is no herd and the wait stays
 * predictable, which is what a person reading the log wants of it.
 *
 * The rule is a value and not a loop, so a caller that sleeps and one that schedules its next
 * attempt from a clock compute the same wait: the sleeps belong to the caller, the policy lives
 * here, and no two callers invent it twice.
 */
class exponential_backoff final {
public:
    /**
     * @param first The wait after the first failure. Zero waits at once.
     * @param ceiling The longest wait, however many failures there have been.
     */
    explicit exponential_backoff(std::chrono::milliseconds first,
                                 std::chrono::milliseconds ceiling)
        : first_(first)
        , ceiling_(std::max(ceiling, first)) {}

    /// The wait after @p failures failures: no failures means no wait.
    [[nodiscard]] std::chrono::milliseconds after(std::size_t failures) const {
        if (failures == 0)
            return std::chrono::milliseconds{0};
        auto wait = first_;
        // Doubling stops at the ceiling, so a very large count costs no more than the ceiling.
        for (std::size_t i = 1; i < failures && wait < ceiling_; ++i)
            wait *= 2;
        return std::min(wait, ceiling_);
    }

    [[nodiscard]] std::chrono::milliseconds first() const {
        return first_;
    }

    [[nodiscard]] std::chrono::milliseconds ceiling() const {
        return ceiling_;
    }

private:
    std::chrono::milliseconds first_;
    std::chrono::milliseconds ceiling_;
};

}

#endif
