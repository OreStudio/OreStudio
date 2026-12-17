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
#include "calendar_names_fixture.hpp"
#include "ores.ore.core/domain/calendar_names.hpp"
#include "ores.ore.core/domain/conventions_mapper.hpp"
#include "ores.ore.core/domain/conventions_package.hpp"
#include "ores.ore.core/xml/generated/conventions.hpp"
#include "ores.ore.core/xml/record.hpp"
#include <catch2/catch_test_macros.hpp>
#include <optional>
#include <stdexcept>
#include <string>
#include <string_view>
#include <vector>

constexpr const char* calendar_name_tags = "[calendar_names]";

namespace {

using ores::ore::domain::calendar_names;
using ores::ore::tests::fixture_calendar_names;
using ores::ore::tests::fixture_calendars;
using ores::ore::tests::fixture_names;

ores::ore::domain::conventions_package usd_jpy_advancing_on(std::string calendar) {
    ores::refdata::messaging::fx_convention fx;
    fx.id = "USD-JPY-FX";
    fx.spot_days = 2;
    fx.pair.base_currency = "USD";
    fx.pair.quote_currency = "JPY";
    fx.convention.pip_factor = 0.01;
    fx.advance_calendars.push_back(std::move(calendar));
    ores::ore::domain::conventions_package package;
    package.fx.push_back(std::move(fx));
    return package;
}

std::string exported(const ores::ore::domain::conventions_package& package,
                     const calendar_names& names) {
    return ores::ore::domain::conventions_mapper::write(
        ores::ore::domain::join_conventions(package, names));
}

}

TEST_CASE("a platform calendar is written as the ORE name its row carries", calendar_name_tags) {
    const auto& names = fixture_calendar_names();
    CHECK(names.ore_name("SouthAfrica") == "ZAR");
    CHECK(names.ore_name("UnitedStates.Settlement") == "USD");
    CHECK(names.ore_name("UnitedKingdom.Exchange") == "XLON");
    CHECK(names.ore_name("TARGET") == "TARGET");
}

TEST_CASE("a platform calendar whose row carries no ORE name has none", calendar_name_tags) {
    const auto& names = fixture_calendar_names();
    CHECK(names.ore_name("France") == std::nullopt);
    CHECK(names.ore_name("Mars") == std::nullopt);
    CHECK(names.ore_name("ZAR") == std::nullopt);
    CHECK(names.ore_name("") == std::nullopt);
}

TEST_CASE("every name ORE accepts reads as the calendar it resolves to", calendar_name_tags) {
    const auto& names = fixture_calendar_names();
    CHECK(names.platform_code("US") == "UnitedStates.Settlement");
    CHECK(names.platform_code("US settlement") == "UnitedStates.Settlement");
    CHECK(names.platform_code("ZAR") == "SouthAfrica");
    CHECK(names.platform_code("London stock exchange") == "UnitedKingdom.Exchange");
}

TEST_CASE("a name that resolves to a joint calendar, or to none, stands for no calendar",
          calendar_name_tags) {
    const auto& names = fixture_calendar_names();
    CHECK(names.platform_code("USUK") == std::nullopt);
    CHECK(names.platform_code("Telbor") == std::nullopt);
    CHECK(names.platform_code("UnitedKingdom.Settlement") == std::nullopt);
    CHECK(names.platform_code("") == std::nullopt);
}

TEST_CASE("NullCalendar reads as itself with no row in either list", calendar_name_tags) {
    const calendar_names names({}, {});
    CHECK(names.ore_name("NullCalendar") == "NullCalendar");
    CHECK(names.platform_code("NullCalendar") == "NullCalendar");
}

TEST_CASE("a platform calendar expression is written in ORE's names, member by member",
          calendar_name_tags) {
    const auto& names = fixture_calendar_names();
    CHECK(names.to_ore("SouthAfrica") == "ZAR");
    CHECK(names.to_ore("UnitedStates.Settlement,UnitedKingdom.Settlement") == "USD,GBP");
    CHECK(names.to_ore("TARGET, Japan") == "TARGET,Japan");
}

TEST_CASE("a platform calendar ORE reads no name for is refused, naming it", calendar_name_tags) {
    const auto r = fixture_calendar_names().to_ore("TARGET,France");
    REQUIRE_FALSE(r);
    CHECK(r.error().find("'France'") != std::string::npos);
}

TEST_CASE("an ORE calendar is read as platform codes in every form ORE writes",
          calendar_name_tags) {
    const auto& names = fixture_calendar_names();
    CHECK(names.to_platform("ZAR") == "SouthAfrica");
    CHECK(names.to_platform("US,UK") == "UnitedStates.Settlement,UnitedKingdom.Settlement");
    CHECK(names.to_platform("ZUB, UK") == "Switzerland,UnitedKingdom.Settlement");
    CHECK(names.to_platform("JoinHolidays(London stock exchange, TARGET)") ==
          "UnitedKingdom.Exchange,TARGET");
    CHECK(names.to_platform("JoinBusinessDays(US,UK)") ==
          "UnitedStates.Settlement,UnitedKingdom.Settlement");
}

TEST_CASE("an ORE calendar that stands for no platform calendar is refused, naming it",
          calendar_name_tags) {
    const auto r = fixture_calendar_names().to_platform("US,Telbor");
    REQUIRE_FALSE(r);
    CHECK(r.error().find("'Telbor'") != std::string::npos);
}

TEST_CASE("an ORE calendar with an empty member is refused", calendar_name_tags) {
    const auto& names = fixture_calendar_names();
    for (const std::string_view ore : {"US,,UK", ",US", "US,", " "})
        CHECK_FALSE(names.to_platform(ore));
}

TEST_CASE("an ORE calendar read in and written out names the same calendars", calendar_name_tags) {
    const auto& names = fixture_calendar_names();
    for (const std::string_view ore : {"ZAR", "US,UK", "TARGET", "JP,UK", "US settlement"}) {
        const auto code = names.to_platform(ore);
        REQUIRE(code);
        const auto back = names.to_ore(*code);
        REQUIRE(back);
        CHECK(names.to_platform(*back) == code);
    }
}

TEST_CASE("a changed ORE name in the store reaches the next export with no rebuild",
          calendar_name_tags) {
    const auto package = usd_jpy_advancing_on("UnitedStates.Settlement");
    CHECK(exported(package, fixture_calendar_names()).find("<AdvanceCalendar>USD<") !=
          std::string::npos);

    auto calendars = fixture_calendars();
    for (auto& c : calendars)
        if (c.code == "UnitedStates.Settlement")
            c.ore_name = "US";
    const calendar_names changed(calendars, fixture_names());
    const auto xml = exported(package, changed);
    CHECK(xml.find("<AdvanceCalendar>US<") != std::string::npos);
    CHECK(xml.find("<AdvanceCalendar>USD<") == std::string::npos);
}

TEST_CASE("a writer given no calendar names refuses to translate a calendar", calendar_name_tags) {
    ores::ore::domain::conventions document;
    const ores::ore::xml::record_writer root(
        *ores::ore::xml::generated::conventions::conventions_document().root, &document);
    CHECK_THROWS_AS(root.calendars(), std::runtime_error);
    CHECK_NOTHROW(root.with_calendars(fixture_calendar_names()).calendars());
}

TEST_CASE("a reader passes its calendar names to every child it reads", calendar_name_tags) {
    const auto document = ores::ore::domain::join_conventions(
        usd_jpy_advancing_on("UnitedStates.Settlement"), fixture_calendar_names());
    const auto root =
        ores::ore::xml::record_reader(
            *ores::ore::xml::generated::conventions::conventions_document().root, &document)
            .with_calendars(fixture_calendar_names());
    const auto fx = root.children("FX");
    REQUIRE(fx.size() == 1);
    CHECK(&fx[0].calendars() == &fixture_calendar_names());
}
