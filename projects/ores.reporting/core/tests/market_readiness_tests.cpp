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
#include <algorithm>
#include <catch2/catch_test_macros.hpp>
#include <stdexcept>
#include <string>
#include <vector>

namespace {

using namespace ores::reporting::service;

address_readiness answered(const std::string& uri) {
    return address_readiness{.oresmd_uri = uri, .series_id = "series-" + uri, .gap_cause = ""};
}

address_readiness missing(const std::string& uri) {
    return address_readiness{
        .oresmd_uri = uri, .series_id = std::nullopt, .gap_cause = "no_series"};
}

address_readiness no_point(const std::string& uri) {
    return address_readiness{
        .oresmd_uri = uri, .series_id = "series-" + uri, .gap_cause = "no_point"};
}

trade_requirement needs(const std::string& trade_id, std::vector<std::string> uris) {
    return trade_requirement{.trade_id = trade_id, .oresmd_uris = std::move(uris)};
}

booked_trade in_book(const std::string& trade_id, const std::string& book_id = "book-a") {
    return booked_trade{.book_id = book_id, .trade_id = trade_id};
}

}

TEST_CASE("a_trade_the_run_excluded_is_never_one_it_submits", "[market_readiness]") {
    const auto readiness = decide_market_readiness(
        {in_book("trade-1"), in_book("trade-2")},
        {needs("trade-1", {"EUR-ESTR-6M"}), needs("trade-2", {"USD-SOFR-3M"})},
        {answered("EUR-ESTR-6M"), missing("USD-SOFR-3M")});

    // Only the survivors are exported, so the engine never sees a trade the
    // market did not answer, and its log can never name one as an error. The
    // two readings of the run cannot disagree: what it lost is what it did not
    // submit.
    CHECK(readiness.survivors == std::vector<std::string>{"trade-1"});
    for (const auto& trade_id : readiness.survivors) {
        const auto submitted =
            std::ranges::find(readiness.trades, trade_id, &trade_readiness::trade_id);
        REQUIRE(submitted != readiness.trades.end());
        CHECK(submitted->complete);
    }

    // The excluded trade is the one the readiness row states as incomplete, and
    // the address that stopped it is the gap that says why.
    const auto excluded =
        std::ranges::find(readiness.trades, "trade-2", &trade_readiness::trade_id);
    REQUIRE(excluded != readiness.trades.end());
    CHECK_FALSE(excluded->complete);
    CHECK(excluded->gap_count == 1);
    CHECK(std::ranges::find(readiness.survivors, "trade-2") == readiness.survivors.end());
}

TEST_CASE("a_trade_the_market_answers_in_full_is_complete", "[market_readiness]") {
    const auto readiness = decide_market_readiness(
        {in_book("trade-1")}, {needs("trade-1", {"EUR-ESTR-6M"})}, {answered("EUR-ESTR-6M")});

    REQUIRE(readiness.booked == 1);
    REQUIRE(readiness.complete == 1);
    REQUIRE(readiness.excluded == 0);
    REQUIRE(readiness.survivors == std::vector<std::string>{"trade-1"});
    REQUIRE(readiness.trades.at(0).complete);
    REQUIRE(readiness.trades.at(0).gap_count == 0);
    REQUIRE(readiness.addresses.at(0).oresmd_uri == "EUR-ESTR-6M");
    REQUIRE(readiness.addresses.at(0).series_id ==
            std::optional<std::string>("series-EUR-ESTR-6M"));
    REQUIRE(readiness.addresses.at(0).gap_cause.empty());
}

TEST_CASE("a_trade_whose_series_is_absent_is_left_out", "[market_readiness]") {
    const auto readiness = decide_market_readiness(
        {in_book("trade-1")}, {needs("trade-1", {"EUR-ESTR-6M"})}, {missing("EUR-ESTR-6M")});

    REQUIRE(readiness.complete == 0);
    REQUIRE(readiness.excluded == 1);
    REQUIRE(readiness.survivors.empty());
    REQUIRE_FALSE(readiness.has_a_valuation());
    REQUIRE(readiness.trades.at(0).gap_count == 1);
    REQUIRE(readiness.addresses.at(0).gap_cause == "no_series");
    REQUIRE_FALSE(readiness.addresses.at(0).series_id.has_value());
}

TEST_CASE("a_series_with_no_point_at_the_as_of_is_a_gap_of_its_own", "[market_readiness]") {
    const auto readiness = decide_market_readiness(
        {in_book("trade-1")}, {needs("trade-1", {"EUR-ESTR-6M"})}, {no_point("EUR-ESTR-6M")});

    REQUIRE(readiness.excluded == 1);
    REQUIRE(readiness.addresses.at(0).gap_cause == "no_point");
    REQUIRE(readiness.addresses.at(0).series_id ==
            std::optional<std::string>("series-EUR-ESTR-6M"));
}

TEST_CASE("a_trade_that_names_no_address_is_complete", "[market_readiness]") {
    const auto readiness =
        decide_market_readiness({in_book("trade-1")}, {needs("trade-1", {})}, {});

    REQUIRE(readiness.complete == 1);
    REQUIRE(readiness.excluded == 0);
    REQUIRE(readiness.survivors == std::vector<std::string>{"trade-1"});
    REQUIRE(readiness.addresses.empty());
}

TEST_CASE("an_incomplete_trade_keeps_the_addresses_its_book_needs", "[market_readiness]") {
    const auto readiness = decide_market_readiness(
        {in_book("trade-1"), in_book("trade-2", "book-b")},
        {needs("trade-1", {"EUR-ESTR-6M", "USD-SOFR-3M"}), needs("trade-2", {"EUR-ESTR-6M"})},
        {answered("EUR-ESTR-6M"), missing("USD-SOFR-3M")});

    REQUIRE(readiness.booked == 2);
    REQUIRE(readiness.complete == 1);
    REQUIRE(readiness.excluded == 1);
    REQUIRE(readiness.survivors == std::vector<std::string>{"trade-2"});
    REQUIRE(readiness.trades.at(0).trade_id == "trade-1");
    REQUIRE(readiness.trades.at(0).gap_count == 1);
    REQUIRE(readiness.trades.at(1).complete);

    // Each row states the book that holds its trade, so a book's loss is a
    // grouping of the rows rather than a join made at read time.
    CHECK(readiness.trades.at(0).book_id == "book-a");
    CHECK(readiness.trades.at(1).book_id == "book-b");

    // The incomplete trade names the address it lost, and nothing else is a gap.
    REQUIRE(readiness.gaps.size() == 1);
    CHECK(readiness.gaps.at(0).trade_id == "trade-1");
    CHECK(readiness.gaps.at(0).oresmd_uri == "USD-SOFR-3M");

    // The address two trades name is one row, stated once.
    REQUIRE(readiness.addresses.size() == 2);
    REQUIRE(readiness.addresses.at(0).oresmd_uri == "EUR-ESTR-6M");
    REQUIRE(readiness.addresses.at(1).oresmd_uri == "USD-SOFR-3M");
    REQUIRE(readiness.addresses.at(1).gap_cause == "no_series");
}

TEST_CASE("a_trade_named_twice_is_counted_once", "[market_readiness]") {
    const auto readiness = decide_market_readiness({in_book("trade-1"), in_book("trade-1")},
                                                   {needs("trade-1", {"EUR-ESTR-6M"})},
                                                   {answered("EUR-ESTR-6M")});

    REQUIRE(readiness.booked == 1);
    REQUIRE(readiness.complete == 1);
    REQUIRE(readiness.survivors.size() == 1);
}

TEST_CASE("a_trade_the_requirements_do_not_cover_is_refused", "[market_readiness]") {
    REQUIRE_THROWS_AS(decide_market_readiness({in_book("trade-1")}, {}, {answered("EUR-ESTR-6M")}),
                      std::invalid_argument);
}

TEST_CASE("an_address_the_market_read_does_not_answer_is_refused", "[market_readiness]") {
    REQUIRE_THROWS_AS(
        decide_market_readiness({in_book("trade-1")}, {needs("trade-1", {"EUR-ESTR-6M"})}, {}),
        std::invalid_argument);
}

TEST_CASE("only_a_grid_book_reaches_the_engine_and_a_manual_book_is_stated_apart",
          "[market_readiness]") {
    const auto scope = split_by_valuation_route({{.book_id = "grid", .valuation_route = "Grid"},
                                                 {.book_id = "manual", .valuation_route = "Manual"},
                                                 {.book_id = "none", .valuation_route = "None"},
                                                 {.book_id = "unread", .valuation_route = ""}});
    CHECK(scope.engine_books == std::vector<std::string>{"grid", "unread"});
    CHECK(scope.manual_books == std::vector<std::string>{"manual"});
}
