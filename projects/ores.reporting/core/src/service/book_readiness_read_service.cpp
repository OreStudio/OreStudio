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
#include "ores.reporting.core/service/book_readiness_read_service.hpp"
#include "ores.database/query_builder/execute.hpp"
#include "ores.logging/logger.hpp"
#include <algorithm>

namespace ores::reporting::service {

using namespace ores::logging;

namespace {

auto& lg() {
    static auto instance =
        ores::logging::make_logger("ores.reporting.service.book_readiness_read_service");
    return instance;
}

}

book_readiness_read_service::book_readiness_read_service(const ores::database::context& ctx)
    : ctx_(ctx) {}

std::vector<messaging::report_book_trade_readiness>
book_readiness_read_service::read(const std::string& report_instance_id) {
    ORES_LOG_SEV(lg(), ores::logging::debug)
        << "Reading the book readiness of run " << report_instance_id;

    const auto tenant_id = ctx_.tenant_id().to_string();
    std::vector<messaging::report_book_trade_readiness> books;

    // The counts, one row per book the run's scope held. A book whose trades
    // the market answered in full still belongs to the answer, which is why the
    // join below is not the only statement here.
    const auto counted = ores::database::query_builder::execute_parameterized_multi_column_query(
        ctx_,
        "SELECT t.book_id::text,"
        "       count(*)::text,"
        "       count(*) FILTER (WHERE t.complete)::text"
        " FROM ores_reporting_report_trade_market_readinesses_tbl t"
        " WHERE t.tenant_id = $1::uuid"
        "   AND t.report_instance_id = $2::uuid"
        "   AND t.valid_to = ores_utility_infinity_timestamp_fn()"
        " GROUP BY t.book_id"
        " ORDER BY t.book_id",
        {tenant_id, report_instance_id},
        lg(),
        "Counting the trades of each book the run's scope held");

    for (const auto& row : counted) {
        if (row.size() < 3 || !row[0] || !row[1] || !row[2])
            continue;
        messaging::report_book_trade_readiness book;
        book.book_id = *row[0];
        book.booked = std::stoll(*row[1]);
        book.valued = std::stoll(*row[2]);
        book.not_valued = book.booked - book.valued;
        books.push_back(std::move(book));
    }

    // The trades the run left out, each with every address that stopped it and
    // the cause the market stated. Only an incomplete trade is joined, so a
    // trade the run valued is never named as one it lost.
    const auto lost = ores::database::query_builder::execute_parameterized_multi_column_query(
        ctx_,
        "SELECT t.book_id::text, t.trade_id, g.oresmd_uri, a.gap_cause"
        " FROM ores_reporting_report_trade_market_readinesses_tbl t"
        " JOIN ores_reporting_report_trade_market_gaps_tbl g"
        "   ON g.tenant_id = t.tenant_id"
        "  AND g.party_id = t.party_id"
        "  AND g.report_instance_id = t.report_instance_id"
        "  AND g.trade_id = t.trade_id"
        "  AND g.valid_to = ores_utility_infinity_timestamp_fn()"
        " JOIN ores_reporting_report_address_market_readinesses_tbl a"
        "   ON a.tenant_id = g.tenant_id"
        "  AND a.party_id = g.party_id"
        "  AND a.report_instance_id = g.report_instance_id"
        "  AND a.oresmd_uri = g.oresmd_uri"
        "  AND a.valid_to = ores_utility_infinity_timestamp_fn()"
        " WHERE t.tenant_id = $1::uuid"
        "   AND t.report_instance_id = $2::uuid"
        "   AND t.valid_to = ores_utility_infinity_timestamp_fn()"
        "   AND NOT t.complete"
        " ORDER BY t.book_id, t.trade_id, g.oresmd_uri",
        {tenant_id, report_instance_id},
        lg(),
        "Reading the trades the run left out and why");

    for (const auto& row : lost) {
        if (row.size() < 4 || !row[0] || !row[1] || !row[2] || !row[3])
            continue;
        const auto book =
            std::ranges::find(books, *row[0], &messaging::report_book_trade_readiness::book_id);
        if (book == books.end())
            continue;
        if (book->unvalued.empty() || book->unvalued.back().trade_id != *row[1])
            book->unvalued.push_back({.trade_id = *row[1]});
        book->unvalued.back().addresses.push_back({.oresmd_uri = *row[2], .gap_cause = *row[3]});
    }
    return books;
}

}
