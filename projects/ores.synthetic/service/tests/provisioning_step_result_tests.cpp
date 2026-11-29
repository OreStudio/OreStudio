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
#include "ores.synthetic.api/domain/trade_population_plan.hpp"
#include "ores.synthetic.service/messaging/provisioning_step_handler.hpp"
#include "ores.utility/codec/json_codec.hpp"
#include "ores.utility/codec/wire_fields.hpp"
#include <boost/lexical_cast.hpp>
#include <boost/uuid/uuid.hpp>
#include <boost/uuid/uuid_io.hpp>
#include <catch2/catch_test_macros.hpp>
#include <functional>
#include <string>

using ores::synthetic::domain::book_population_outcome;
using ores::synthetic::domain::trade_type_outcome;
using ores::synthetic::messaging::provision_step_result;
using ores::synthetic::messaging::stated_books;

namespace {

const boost::uuids::uuid a_book_id =
    boost::lexical_cast<boost::uuids::uuid>("6f1d9e54-8a1b-4c37-9a1e-2d7f5c8b0a41");

book_population_outcome a_planned_book(std::uint32_t planned,
                                       std::uint32_t written,
                                       std::uint32_t present,
                                       std::vector<trade_type_outcome> types) {
    book_population_outcome book;
    book.book_id = a_book_id;
    book.planned = planned;
    book.written = written;
    book.already_present = present;
    book.type_outcomes = std::move(types);
    return book;
}

trade_type_outcome a_planned_type(std::string code, std::uint32_t planned, std::string reason) {
    trade_type_outcome type;
    type.trade_type_code = std::move(code);
    type.planned = planned;
    type.reason = std::move(reason);
    return type;
}

}

TEST_CASE("a_stated_book_carries_the_counts_and_the_name_the_reader_resolved", "[messaging]") {
    const auto book = a_planned_book(8, 6, 2, {});

    const auto stated =
        stated_books({book}, [](const auto&) { return std::string("IR_EUR_01"); }).front();

    CHECK(stated.book_id == boost::uuids::to_string(a_book_id));
    CHECK(stated.book == "IR_EUR_01");
    CHECK(stated.planned == 8);
    CHECK(stated.written == 6);
    CHECK(stated.already_present == 2);
}

TEST_CASE("a_stated_book_keeps_why_a_type_was_not_booked", "[messaging]") {
    const auto book = a_planned_book(8,
                                     6,
                                     0,
                                     {a_planned_type("Swap", 6, ""),
                                      a_planned_type("Swaption", 0, "the book permits no swaption"),
                                      a_planned_type("CapFloor", 0, "")});

    const auto stated =
        stated_books({book}, [](const auto&) { return std::string("IR_EUR_01"); }).front();

    REQUIRE(stated.types.size() == 3);
    CHECK(stated.types[0].trade_type_code == "Swap");
    CHECK(stated.types[0].planned == 6);
    CHECK(stated.types[0].reason.empty());
    // A type that booked nothing keeps the planner's own words.
    CHECK(stated.types[1].trade_type_code == "Swaption");
    CHECK(stated.types[1].planned == 0);
    CHECK(stated.types[1].reason == "the book permits no swaption");
    // A type the planner gave no reason for stays without one rather than gaining a word.
    CHECK(stated.types[2].reason.empty());
}

TEST_CASE("a_step_result_states_each_book_through_the_wire", "[messaging]") {
    provision_step_result result;
    result.kind = "generate_trades";
    result.configs.push_back("a-config");
    result.parties.push_back("a-party");
    result.books = stated_books(
        {a_planned_book(8,
                        6,
                        2,
                        {a_planned_type("Swap", 6, ""),
                         a_planned_type("Swaption", 0, "the book permits no swaption")})},
        [](const auto&) { return std::string("IR_EUR_01"); });

    const auto text = ores::utility::codec::json::write(result);
    const auto read = ores::utility::codec::json::try_read<provision_step_result>(text);

    REQUIRE(read.has_value());
    REQUIRE(read->books.size() == 1);
    const auto& book = read->books.front();
    CHECK(book.book_id == boost::uuids::to_string(a_book_id));
    CHECK(book.book == "IR_EUR_01");
    CHECK(book.planned == 8);
    CHECK(book.written == 6);
    CHECK(book.already_present == 2);
    REQUIRE(book.types.size() == 2);
    CHECK(book.types[1].trade_type_code == "Swaption");
    CHECK(book.types[1].reason == "the book permits no swaption");
}
