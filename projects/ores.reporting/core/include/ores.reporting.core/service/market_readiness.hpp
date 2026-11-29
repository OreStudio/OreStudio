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
#ifndef ORES_REPORTING_CORE_SERVICE_MARKET_READINESS_HPP
#define ORES_REPORTING_CORE_SERVICE_MARKET_READINESS_HPP

#include "ores.reporting.core/export.hpp"
#include <cstddef>
#include <optional>
#include <stdexcept>
#include <string>
#include <vector>

namespace ores::reporting::service {

/**
 * @brief The market's answer for one address a run needs.
 *
 * The answer and the run's record of it are one fact, so one type states both:
 * the address, the series that answers it, and why it does not when nothing
 * does. The cause is the text the market data component states, which this
 * component records rather than decides.
 */
struct address_readiness final {
    std::string oresmd_uri;
    /// The series that answers the address, absent when nothing holds it.
    std::optional<std::string> series_id;
    /// Why the market does not answer it, empty when it does.
    std::string gap_cause;
};

/**
 * @brief One trade and the addresses its instruments name.
 */
struct trade_requirement final {
    std::string trade_id;
    std::vector<std::string> oresmd_uris;
};

/**
 * @brief One trade the run's scope holds, and the book that holds it.
 *
 * The book travels with the trade because a trade is not merely complete, it is
 * complete in a book: the book is the level a firm grants a mandate to, and a
 * reader asking why a trade was left out asks it of the book that lost it.
 */
struct booked_trade final {
    std::string book_id;
    std::string trade_id;
};

/**
 * @brief What the run records about one trade.
 */
struct trade_readiness final {
    std::string book_id;
    std::string trade_id;
    bool complete = false;
    std::size_t gap_count = 0;
};

/**
 * @brief One address an incomplete trade named that the market did not answer.
 */
struct trade_gap final {
    std::string trade_id;
    std::string oresmd_uri;
};

/**
 * @brief The run's readiness, decided from what each trade needs and what the
 * market answered.
 */
struct market_readiness final {
    /// One entry per distinct address the run needs, in ascending address order.
    std::vector<address_readiness> addresses;
    /// One entry per trade the scope holds, in the order the trades were named.
    std::vector<trade_readiness> trades;
    /// One entry per unanswered address of an incomplete trade, in the order the
    /// trades were named and each trade's addresses in byte order.
    std::vector<trade_gap> gaps;
    /// How many trades the scope holds.
    std::size_t booked = 0;
    /// How many the market answered in full, which are the ones to submit.
    std::size_t complete = 0;
    /// How many the run leaves out.
    std::size_t excluded = 0;
    /// The trades the run may submit, in the order they were named.
    std::vector<std::string> survivors;

    /// Whether the run has a valuation to produce at all.
    [[nodiscard]] bool has_a_valuation() const {
        return complete > 0;
    }
};

/**
 * @brief Decides which of a run's trades its market can answer.
 *
 * A trade is complete when every address its instruments name is answered, and
 * a trade that names no address is complete because it needs nothing. An
 * incomplete trade is left out of the run rather than failed by the engine, so
 * the counts partition the population: booked is complete plus excluded.
 *
 * @param trades Every trade the run's scope holds, each with the book that
 *               holds it. A trade named twice is counted once.
 * @param requirements What each of those trades needs, one entry per trade.
 * @param answers The market's answer for every address the trades name, one
 *                entry per distinct address.
 *
 * @throws std::invalid_argument when a trade the scope holds has no entry, or
 *         when an address a trade names is not answered by @p answers. Both are
 *         refusals of the caller's message, not a state of the market: treating
 *         an unstated answer as either complete or incomplete would send a
 *         trade the run cannot value to the engine, or frighten a reader with a
 *         gap nobody measured.
 */
[[nodiscard]] ORES_REPORTING_CORE_EXPORT market_readiness
decide_market_readiness(const std::vector<booked_trade>& trades,
                        const std::vector<trade_requirement>& requirements,
                        const std::vector<address_readiness>& answers);

}

#endif
