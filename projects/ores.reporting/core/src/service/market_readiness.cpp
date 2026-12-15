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

readiness_summary summarise_market_readiness(const market_readiness& readiness) {
    readiness_summary out;
    out.booked = readiness.booked;
    out.complete = readiness.complete;
    out.excluded = readiness.excluded;

    std::map<std::string, const address_readiness*> answer_of;
    for (const auto& one : readiness.addresses)
        answer_of[one.oresmd_uri] = &one;

    std::map<std::string, std::vector<const trade_gap*>> gaps_of;
    for (const auto& gap : readiness.gaps)
        gaps_of[gap.trade_id].push_back(&gap);

    // A cause and the remedy it implies are one break: the same missing element
    // is not two purchases because two fields state it.
    using break_key = std::pair<std::string, std::string>;
    std::map<break_key, readiness_break> break_of;
    std::map<break_key, std::set<std::string>> addresses_of;
    std::map<break_key, std::set<std::string>> trades_of;
    std::map<break_key, std::set<std::string>> books_of;
    std::map<std::string, book_readiness> book_of;

    for (const auto& trade : readiness.trades) {
        auto& book = book_of[trade.book_id];
        book.book_id = trade.book_id;
        ++book.booked;
        if (trade.complete)
            ++book.complete;
        else
            ++book.excluded;

        trade_readiness_answer answer{
            .book_id = trade.book_id, .trade_id = trade.trade_id, .complete = trade.complete};
        std::set<break_key> stops;
        const auto found = gaps_of.find(trade.trade_id);
        if (found != gaps_of.end()) {
            for (const auto* gap : found->second) {
                const auto& one = *answer_of.at(gap->oresmd_uri);
                answer.gaps.push_back(trade_gap_answer{.oresmd_uri = gap->oresmd_uri,
                                                       .gap_cause = one.gap_cause,
                                                       .remedy_code = one.remedy_code});
                const break_key key{one.gap_cause, one.remedy_code};
                addresses_of[key].insert(gap->oresmd_uri);
                trades_of[key].insert(trade.trade_id);
                books_of[key].insert(trade.book_id);
                stops.insert(key);
                break_of[key];
            }
        }
        // One cause is what a remedy buys: a trade two causes stop is freed by
        // neither of them alone, so it counts under no break.
        if (stops.size() == 1)
            ++break_of[*stops.begin()].trades_freed;
        out.trades.push_back(std::move(answer));
    }

    out.breaks.reserve(break_of.size());
    for (auto& [key, one] : break_of) {
        one.gap_cause = key.first;
        one.remedy_code = key.second;
        one.addresses = addresses_of[key].size();
        one.trades = trades_of[key].size();
        one.books = books_of[key].size();
        out.breaks.push_back(one);
    }

    out.books.reserve(book_of.size());
    for (const auto& entry : book_of)
        out.books.push_back(entry.second);
    return out;
}

valuation_scope split_by_valuation_route(const std::vector<book_route>& books) {
    valuation_scope out;
    for (const auto& book : books) {
        if (book.valuation_route == "Manual")
            out.manual_books.push_back(book.book_id);
        else if (book.valuation_route != "None")
            out.engine_books.push_back(book.book_id);
    }
    return out;
}

}
