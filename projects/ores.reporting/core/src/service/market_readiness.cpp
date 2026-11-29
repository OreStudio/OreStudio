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
#include "ores.reporting.core/service/market_readiness.hpp"
#include <map>
#include <set>
#include <utility>

namespace ores::reporting::service {

namespace {

/*
 * The trades in the order they were named, each once. A caller that names a
 * trade twice is a caller with a duplicate somewhere upstream, and counting it
 * twice would break the partition the record exists to state.
 */
std::vector<booked_trade> distinct_in_order(const std::vector<booked_trade>& trades) {
    std::vector<booked_trade> out;
    std::set<std::string> seen;
    out.reserve(trades.size());
    for (const auto& trade : trades)
        if (seen.insert(trade.trade_id).second)
            out.push_back(trade);
    return out;
}

}

market_readiness decide_market_readiness(const std::vector<booked_trade>& trades,
                                         const std::vector<trade_requirement>& requirements,
                                         const std::vector<address_readiness>& answers) {
    std::map<std::string, address_readiness> answer_of;
    for (const auto& answer : answers)
        answer_of[answer.oresmd_uri] = answer;

    std::map<std::string, const trade_requirement*> requirement_of;
    for (const auto& one : requirements)
        requirement_of[one.trade_id] = &one;

    market_readiness out;
    const auto booked = distinct_in_order(trades);
    out.booked = booked.size();

    std::set<std::string> addresses;
    for (const auto& trade : booked) {
        const auto& trade_id = trade.trade_id;
        const auto found = requirement_of.find(trade_id);
        if (found == requirement_of.end())
            throw std::invalid_argument("market readiness: the trade '" + trade_id +
                                        "' is in the scope and has no requirement entry");

        const auto& needed = found->second->oresmd_uris;
        trade_readiness entry{.book_id = trade.book_id, .trade_id = trade_id};
        for (const auto& uri : needed) {
            const auto answer = answer_of.find(uri);
            if (answer == answer_of.end())
                throw std::invalid_argument("market readiness: the trade '" + trade_id +
                                            "' names the address '" + uri +
                                            "', which the market read did not answer");
            addresses.insert(uri);
            if (answer->second.gap_cause.empty())
                continue;
            ++entry.gap_count;
            out.gaps.push_back(trade_gap{.trade_id = trade_id, .oresmd_uri = uri});
        }
        entry.complete = entry.gap_count == 0;
        if (entry.complete) {
            ++out.complete;
            out.survivors.push_back(trade_id);
        }
        out.trades.push_back(std::move(entry));
    }
    out.excluded = out.booked - out.complete;

    out.addresses.reserve(addresses.size());
    for (const auto& uri : addresses)
        out.addresses.push_back(answer_of.at(uri));
    return out;
}

}
