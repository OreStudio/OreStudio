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
 * this program; if not, write to the Free Software Foundation, Inc., 51 Franklin
 * Street, Fifth Floor, Boston, MA 02110-1301, USA.
 */
#include "ores.ore.core/domain/calendar_names.hpp"
#include <catch2/catch_test_macros.hpp>
#include <optional>
#include <string_view>

constexpr const char* calendar_name_tags = "[calendar_names]";

namespace {

using ores::ore::domain::ore_calendar_name;

}

TEST_CASE("a settlement calendar takes the currency code ORE's parser registers",
          calendar_name_tags) {
    CHECK(ore_calendar_name("SouthAfrica") == "ZAR");
    CHECK(ore_calendar_name("NewZealand") == "NZD");
    CHECK(ore_calendar_name("SouthKorea.Settlement") == "KRW");
    CHECK(ore_calendar_name("UnitedKingdom.Settlement") == "GBP");
    CHECK(ore_calendar_name("UnitedStates.Settlement") == "USD");
    CHECK(ore_calendar_name("CzechRepublic") == "CZK");
    CHECK(ore_calendar_name("Poland") == "PLN");
    CHECK(ore_calendar_name("China.SSE") == "CNY");
}

TEST_CASE("a calendar ORE reads under its platform code keeps it", calendar_name_tags) {
    CHECK(ore_calendar_name("TARGET") == "TARGET");
    CHECK(ore_calendar_name("Japan") == "Japan");
    CHECK(ore_calendar_name("WeekendsOnly") == "WeekendsOnly");
}

TEST_CASE("an exchange calendar takes its market identifier", calendar_name_tags) {
    CHECK(ore_calendar_name("UnitedKingdom.Exchange") == "XLON");
    CHECK(ore_calendar_name("UnitedStates.NYSE") == "XNYS");
    CHECK(ore_calendar_name("Canada.TSX") == "XTSE");
}

TEST_CASE("a calendar with no currency or market code takes ORE's country-description name",
          calendar_name_tags) {
    CHECK(ore_calendar_name("UnitedStates.SOFR") == "US-SOFR");
    CHECK(ore_calendar_name("UnitedStates.FederalReserve") == "US-FED");
    CHECK(ore_calendar_name("Germany.Settlement") == "DE");
}

TEST_CASE("a calendar ORE does not construct takes the name of the one it does",
          calendar_name_tags) {
    CHECK(ore_calendar_name("Israel.Settlement") == "ILS");
    CHECK(ore_calendar_name("Indonesia.BEJ") == "IDR");
}

TEST_CASE("a calendar ORE reads no name for gives nothing", calendar_name_tags) {
    CHECK(ore_calendar_name("France") == std::nullopt);
    CHECK(ore_calendar_name("Slovakia") == std::nullopt);
    CHECK(ore_calendar_name("US.FOMC") == std::nullopt);
}

TEST_CASE("a name that is not a platform code gives nothing", calendar_name_tags) {
    CHECK(ore_calendar_name("UK settlement") == std::nullopt);
    CHECK(ore_calendar_name("ZAR") == std::nullopt);
    CHECK(ore_calendar_name("") == std::nullopt);
}
