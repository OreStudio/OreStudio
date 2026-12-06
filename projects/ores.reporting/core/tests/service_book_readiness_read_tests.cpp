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
#include "ores.logging/logger.hpp"
#include "ores.reporting.api/messaging/report_trade_market_readiness_protocol.hpp"
#include "ores.reporting.core/service/book_readiness_read_service.hpp"
#include "ores.reporting.core/service/market_readiness.hpp"
#include "ores.reporting.core/service/market_readiness_recorder.hpp"
#include "ores.testing/make_generation_context.hpp"
#include "ores.testing/scoped_database_helper.hpp"
#include "report_instance_test_fixture.hpp"
#include "test_suite.hpp"
#include <boost/uuid/random_generator.hpp>
#include <catch2/catch_test_macros.hpp>
#include <chrono>
#include <string>
#include <vector>

/**
 * @file service_book_readiness_read_tests.cpp
 * @brief What a run lost, read back per book.
 *
 * The readiness rows state a trade's book and whether the market answered it,
 * the gaps name the addresses that stopped an incomplete trade, and the address
 * rows state the market's own cause. The cases below pin that the read folds the
 * three into one answer per book, and that a trade the run valued is never named
 * as one it lost.
 */

namespace {

using namespace ores::logging;
using namespace ores::reporting::service;

address_readiness an_answer_read_for(const std::string& uri) {
    return address_readiness{.oresmd_uri = uri, .series_id = "series-" + uri, .gap_cause = ""};
}

address_readiness an_absent_series_read_for(const std::string& uri) {
    return address_readiness{
        .oresmd_uri = uri, .series_id = std::nullopt, .gap_cause = "no_series"};
}

trade_requirement a_trade_needing_read(const std::string& trade_id, std::vector<std::string> uris) {
    return trade_requirement{.trade_id = trade_id, .oresmd_uris = std::move(uris)};
}

booked_trade a_trade_in_book_read(const std::string& trade_id, const std::string& book_id) {
    return booked_trade{.book_id = book_id, .trade_id = trade_id};
}

}

TEST_CASE("a_run_states_what_each_book_booked_valued_and_lost_with_the_cause",
          "[market_readiness][read]") {
    auto lg(make_logger(test_suite));
    ores::testing::scoped_database_helper h;
    auto gen = ores::testing::make_generation_context(h);
    const auto ctx = ores::reporting::tests::write_party_and_scope_context(h, gen);

    // Two books: the first loses a trade to an address the market does not hold,
    // the second values both of its trades.
    const auto readiness = decide_market_readiness(
        {a_trade_in_book_read("trade-1", "book-a"),
         a_trade_in_book_read("trade-2", "book-a"),
         a_trade_in_book_read("trade-3", "book-b")},
        {a_trade_needing_read("trade-1", {"oresmd://ir/EUR?type=fixing&index=estr&tenor=6M"}),
         a_trade_needing_read("trade-2", {"oresmd://ir/USD?type=fixing&index=sofr&tenor=3M"}),
         a_trade_needing_read("trade-3", {"oresmd://ir/EUR?type=fixing&index=estr&tenor=6M"})},
        {an_answer_read_for("oresmd://ir/EUR?type=fixing&index=estr&tenor=6M"),
         an_absent_series_read_for("oresmd://ir/USD?type=fixing&index=sofr&tenor=3M")});
    REQUIRE(readiness.excluded == 1);

    const auto instance_id = boost::uuids::random_generator()();
    market_readiness_recorder recorder(ctx);
    REQUIRE(recorder
                .record(readiness_subject{.party_id = *ctx.party_id(),
                                          .report_instance_id = instance_id,
                                          .as_of = std::chrono::system_clock::now()},
                        readiness)
                .empty());

    book_readiness_read_service read(ctx);
    const auto books = read.read(boost::uuids::to_string(instance_id));
    ORES_LOG_SEV(lg, debug) << "Books read: " << books.size();
    REQUIRE(books.size() == 2);

    // Ascending book order, so two reads of one run read alike.
    CHECK(books.at(0).book_id == "book-a");
    CHECK(books.at(0).booked == 2);
    CHECK(books.at(0).valued == 1);
    CHECK(books.at(0).not_valued == 1);

    // The trade the run lost is named with the address that stopped it and the
    // cause the market stated, so a reader does not follow the address to ask.
    REQUIRE(books.at(0).unvalued.size() == 1);
    CHECK(books.at(0).unvalued.at(0).trade_id == "trade-2");
    REQUIRE(books.at(0).unvalued.at(0).addresses.size() == 1);
    CHECK(books.at(0).unvalued.at(0).addresses.at(0).oresmd_uri ==
          "oresmd://ir/USD?type=fixing&index=sofr&tenor=3M");
    CHECK(books.at(0).unvalued.at(0).addresses.at(0).gap_cause == "no_series");

    // The book that lost nothing keeps its counts and names no trade, and the
    // trade it valued is not read as one it lost.
    CHECK(books.at(1).book_id == "book-b");
    CHECK(books.at(1).booked == 1);
    CHECK(books.at(1).valued == 1);
    CHECK(books.at(1).not_valued == 0);
    CHECK(books.at(1).unvalued.empty());
}

TEST_CASE("a_run_whose_scope_held_no_trade_answers_no_book", "[market_readiness][read]") {
    auto lg(make_logger(test_suite));
    ores::testing::scoped_database_helper h;
    auto gen = ores::testing::make_generation_context(h);
    const auto ctx = ores::reporting::tests::write_party_and_scope_context(h, gen);

    book_readiness_read_service read(ctx);
    const auto books = read.read(boost::uuids::to_string(boost::uuids::random_generator()()));
    ORES_LOG_SEV(lg, debug) << "Books read for a run with no readiness: " << books.size();
    CHECK(books.empty());
}
