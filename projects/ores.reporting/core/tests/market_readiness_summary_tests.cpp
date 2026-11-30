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
#include <string>
#include <vector>

// A namespace of its own: the component's suites are built as one translation
// unit, so two files' fixture helpers would otherwise be one set of names.
namespace market_readiness_summary_fixture {

using namespace ores::reporting::service;

const std::string overnight_point =
    "oresmd://ir/GBP?type=series&instrument=zero&quote=rate&curve_id=GBP1D&day_counter=ACT/"
    "365.FIXED";
const std::string bond_a = "oresmd://security/SECA?type=fixing&index=bond";
const std::string bond_b = "oresmd://security/SECB?type=fixing&index=bond";
const std::string bond_c = "oresmd://security/SECC?type=fixing&index=bond";
const std::string bond_d = "oresmd://security/SECD?type=fixing&index=bond";
const std::string estr = "oresmd://ir/EUR?type=series&instrument=zero&quote=rate&curve_id=EUR1D";

address_readiness answered(const std::string& uri) {
    return address_readiness{
        .oresmd_uri = uri, .series_id = "series-" + uri, .gap_cause = "", .remedy_code = "none"};
}

address_readiness no_point(const std::string& uri) {
    return address_readiness{.oresmd_uri = uri,
                             .series_id = "series-" + uri,
                             .gap_cause = "no_point",
                             .remedy_code = "extend_series"};
}

address_readiness no_series(const std::string& uri) {
    return address_readiness{.oresmd_uri = uri,
                             .series_id = std::nullopt,
                             .gap_cause = "no_series",
                             .remedy_code = "fix_reference_data"};
}

trade_requirement needs(const std::string& trade_id, std::vector<std::string> uris) {
    return trade_requirement{.trade_id = trade_id, .oresmd_uris = std::move(uris)};
}

booked_trade in_book(const std::string& trade_id, const std::string& book_id) {
    return booked_trade{.book_id = book_id, .trade_id = trade_id};
}

readiness_summary summarise(const market_readiness& readiness) {
    return summarise_market_readiness(readiness);
}

const readiness_break& break_of(const readiness_summary& summary, const std::string& remedy) {
    const auto found = std::ranges::find(summary.breaks, remedy, &readiness_break::remedy_code);
    REQUIRE(found != summary.breaks.end());
    return *found;
}

/*
 * Six trades across two books, chosen so that every count in a break can differ
 * from every other: one trade stopped by a point, one by a point and a bond, one
 * by a bond alone, one by two bonds, and two that are complete.
 */
market_readiness population() {
    return decide_market_readiness({in_book("trade-a", "book-1"),
                                    in_book("trade-b", "book-1"),
                                    in_book("trade-c", "book-1"),
                                    in_book("trade-d", "book-2"),
                                    in_book("trade-e", "book-2"),
                                    in_book("trade-f", "book-2")},
                                   {needs("trade-a", {estr}),
                                    needs("trade-b", {overnight_point}),
                                    needs("trade-c", {overnight_point, bond_a}),
                                    needs("trade-d", {bond_b}),
                                    needs("trade-e", {}),
                                    needs("trade-f", {bond_c, bond_d})},
                                   {answered(estr),
                                    no_point(overnight_point),
                                    no_series(bond_a),
                                    no_series(bond_b),
                                    no_series(bond_c),
                                    no_series(bond_d)});
}

TEST_CASE("a_summary_states_the_three_counts_the_readiness_decided", "[market_readiness_summary]") {
    const auto summary = summarise(population());

    // The counts are the decided ones, so the summary can never disagree with
    // the record a run writes beside it.
    CHECK(summary.booked == 6);
    CHECK(summary.complete == 2);
    CHECK(summary.excluded == 4);
    CHECK(summary.booked == summary.complete + summary.excluded);
}

TEST_CASE("a_break_counts_the_elements_and_the_trades_one_remedy_covers",
          "[market_readiness_summary]") {
    const auto summary = summarise(population());

    // Four bond fixings, named by three trades in both books, and only two of
    // those trades are stopped by nothing else.
    const auto& bonds = break_of(summary, "fix_reference_data");
    CHECK(bonds.gap_cause == "no_series");
    CHECK(bonds.addresses == 4);
    CHECK(bonds.trades == 3);
    CHECK(bonds.books == 2);
    CHECK(bonds.trades_freed == 2);

    // One overnight curve with no point, named by two trades of one book, only
    // one of which it stops on its own.
    const auto& point = break_of(summary, "extend_series");
    CHECK(point.gap_cause == "no_point");
    CHECK(point.addresses == 1);
    CHECK(point.trades == 2);
    CHECK(point.books == 1);
    CHECK(point.trades_freed == 1);
}

TEST_CASE("a_trade_two_causes_stop_is_freed_by_neither_of_them_alone",
          "[market_readiness_summary]") {
    const auto summary = summarise(population());

    // trade-c needs both a point and a fixing. Buying one of them leaves it
    // excluded, so neither break may claim it as freed.
    CHECK(break_of(summary, "extend_series").trades_freed == 1);
    CHECK(break_of(summary, "fix_reference_data").trades_freed == 2);
    CHECK(break_of(summary, "extend_series").trades_freed +
              break_of(summary, "fix_reference_data").trades_freed ==
          summary.excluded - 1);
}

TEST_CASE("a_book_states_the_trades_it_holds_and_the_ones_it_lost", "[market_readiness_summary]") {
    const auto summary = summarise(population());

    REQUIRE(summary.books.size() == 2);
    CHECK(summary.books[0].book_id == "book-1");
    CHECK(summary.books[0].booked == 3);
    CHECK(summary.books[0].complete == 1);
    CHECK(summary.books[0].excluded == 2);
    CHECK(summary.books[1].book_id == "book-2");
    CHECK(summary.books[1].booked == 3);
    CHECK(summary.books[1].complete == 1);
    CHECK(summary.books[1].excluded == 2);
}

TEST_CASE("a_trade_states_every_address_that_stopped_it", "[market_readiness_summary]") {
    const auto summary = summarise(population());

    REQUIRE(summary.trades.size() == 6);
    const auto& stopped_by_two =
        *std::ranges::find(summary.trades, "trade-c", &trade_readiness_answer::trade_id);
    CHECK_FALSE(stopped_by_two.complete);
    CHECK(stopped_by_two.book_id == "book-1");
    REQUIRE(stopped_by_two.gaps.size() == 2);
    CHECK(stopped_by_two.gaps[0].oresmd_uri == overnight_point);
    CHECK(stopped_by_two.gaps[0].gap_cause == "no_point");
    CHECK(stopped_by_two.gaps[0].remedy_code == "extend_series");
    CHECK(stopped_by_two.gaps[1].oresmd_uri == bond_a);
    CHECK(stopped_by_two.gaps[1].gap_cause == "no_series");
    CHECK(stopped_by_two.gaps[1].remedy_code == "fix_reference_data");

    const auto& complete =
        *std::ranges::find(summary.trades, "trade-a", &trade_readiness_answer::trade_id);
    CHECK(complete.complete);
    CHECK(complete.gaps.empty());
}

TEST_CASE("an_answered_address_is_in_no_break", "[market_readiness_summary]") {
    const auto summary = summarise(population());

    // The address a complete trade needed is in the readiness, and its remedy
    // is none, so no break may name it.
    for (const auto& one : summary.breaks) {
        CHECK_FALSE(one.remedy_code.empty());
        CHECK(one.remedy_code != "none");
        CHECK_FALSE(one.gap_cause.empty());
    }
}

TEST_CASE("a_population_the_market_answers_has_no_break", "[market_readiness_summary]") {
    const auto readiness = decide_market_readiness(
        {in_book("trade-a", "book-1")}, {needs("trade-a", {estr})}, {answered(estr)});
    const auto summary = summarise(readiness);

    CHECK(summary.booked == 1);
    CHECK(summary.complete == 1);
    CHECK(summary.excluded == 0);
    CHECK(summary.breaks.empty());
    REQUIRE(summary.books.size() == 1);
    CHECK(summary.books[0].excluded == 0);
}

TEST_CASE("the_breaks_of_one_population_read_alike_twice", "[market_readiness_summary]") {
    const auto once = summarise(population());
    const auto twice = summarise(population());

    // A screen and a notification may read the same population in either order,
    // so the order of the breaks and the books is the summary's own.
    REQUIRE(once.breaks.size() == twice.breaks.size());
    for (std::size_t i = 0; i < once.breaks.size(); ++i) {
        CHECK(once.breaks[i].gap_cause == twice.breaks[i].gap_cause);
        CHECK(once.breaks[i].remedy_code == twice.breaks[i].remedy_code);
    }
    CHECK(once.breaks[0].remedy_code == "extend_series");
    CHECK(once.breaks[1].remedy_code == "fix_reference_data");
}

}
