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
#include <string>
#include <string_view>

constexpr const char* calendar_name_tags = "[calendar_names]";

namespace {

using ores::ore::domain::ore_calendar_name;
using ores::ore::domain::platform_calendar_code;
using ores::ore::domain::to_ore_calendar;
using ores::ore::domain::to_platform_calendar;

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

TEST_CASE("every ORE name of a platform calendar gives its code", calendar_name_tags) {
    CHECK(platform_calendar_code("US") == "UnitedStates.Settlement");
    CHECK(platform_calendar_code("US settlement") == "UnitedStates.Settlement");
    CHECK(platform_calendar_code("ZAR") == "SouthAfrica");
    CHECK(platform_calendar_code("South Africa") == "SouthAfrica");
    CHECK(platform_calendar_code("London stock exchange") == "UnitedKingdom.Exchange");
    CHECK(platform_calendar_code("NullCalendar") == "NullCalendar");
}

TEST_CASE("a name of no platform calendar gives no code", calendar_name_tags) {
    CHECK(platform_calendar_code("Telbor") == std::nullopt);
    CHECK(platform_calendar_code("US,UK") == std::nullopt);
    CHECK(platform_calendar_code("UnitedKingdom.Settlement") == std::nullopt);
    CHECK(platform_calendar_code("") == std::nullopt);
}

TEST_CASE("a platform calendar expression is written in ORE's names, member by member",
          calendar_name_tags) {
    CHECK(to_ore_calendar("SouthAfrica") == "ZAR");
    CHECK(to_ore_calendar("UnitedStates.Settlement,UnitedKingdom.Settlement") == "USD,GBP");
    CHECK(to_ore_calendar("TARGET, Japan") == "TARGET,Japan");
}

TEST_CASE("a platform calendar ORE reads no name for is refused, naming it", calendar_name_tags) {
    const auto r = to_ore_calendar("TARGET,France");
    REQUIRE_FALSE(r);
    CHECK(r.error().find("'France'") != std::string::npos);
}

TEST_CASE("an ORE calendar is read as platform codes in every form ORE writes",
          calendar_name_tags) {
    CHECK(to_platform_calendar("ZAR") == "SouthAfrica");
    CHECK(to_platform_calendar("US,UK") == "UnitedStates.Settlement,UnitedKingdom.Settlement");
    CHECK(to_platform_calendar("ZUB, UK") == "Switzerland,UnitedKingdom.Settlement");
    CHECK(to_platform_calendar("JoinHolidays(London stock exchange, TARGET)") ==
          "UnitedKingdom.Exchange,TARGET");
    CHECK(to_platform_calendar("JoinBusinessDays(US,UK)") ==
          "UnitedStates.Settlement,UnitedKingdom.Settlement");
}

TEST_CASE("an ORE calendar that stands for no platform calendar is refused, naming it",
          calendar_name_tags) {
    const auto r = to_platform_calendar("US,Telbor");
    REQUIRE_FALSE(r);
    CHECK(r.error().find("'Telbor'") != std::string::npos);
}

TEST_CASE("an ORE alias is written back as the calendar's chosen name", calendar_name_tags) {
    const auto code = to_platform_calendar("US settlement");
    REQUIRE(code);
    CHECK(to_ore_calendar(*code) == "USD");
}

TEST_CASE("an ORE calendar read in and written out names the same calendars", calendar_name_tags) {
    for (const std::string_view ore : {"ZAR", "US,UK", "TARGET", "JP,UK"}) {
        const auto code = to_platform_calendar(ore);
        REQUIRE(code);
        const auto back = to_ore_calendar(*code);
        REQUIRE(back);
        CHECK(to_platform_calendar(*back) == code);
    }
}
