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
#include "ores.marketdata.official/config/options.hpp"
#include "ores.marketdata.official/config/parser.hpp"
#include <catch2/catch_test_macros.hpp>
#include <sstream>

using ores::marketdata::official::config::parse_source;

TEST_CASE("a_source_names_its_adapter_and_its_key", "[config][options]") {
    const auto source = parse_source("ecb-frankfurter:ecb:frankfurter:ECB");

    REQUIRE(source.has_value());
    CHECK(source->source_name == "ecb-frankfurter");
    CHECK(source->provider_code == "ecb");
    CHECK(source->adapter_code == "frankfurter");
    CHECK(source->key == "ECB");
}

TEST_CASE("a_source_without_four_parts_is_refused", "[config][options]") {
    CHECK_FALSE(parse_source("ecb-frankfurter:ecb:ECB").has_value());
    CHECK_FALSE(parse_source("ecb-frankfurter:ecb:frankfurter:ECB:extra").has_value());
    CHECK_FALSE(parse_source("ecb-frankfurter:ecb:frankfurter:ECB:0").has_value());
    CHECK_FALSE(parse_source("ecb-frankfurter:ecb:frankfurter:ECB:36526").has_value());
    CHECK_FALSE(parse_source("ecb-frankfurter:ecb:frankfurter:ECB:13515:extra").has_value());
    CHECK_FALSE(parse_source("ecb-frankfurter:ecb::ECB").has_value());
    CHECK_FALSE(parse_source("").has_value());
}

TEST_CASE("a_source_may_state_its_own_history_in_days", "[config][options]") {
    const auto curve = parse_source("ustreasury-par-yield:ustreasury:fred_cmt:CMT:13515");
    REQUIRE(curve.has_value());
    CHECK(curve->key == "CMT");
    REQUIRE(curve->backfill_days.has_value());
    CHECK(*curve->backfill_days == 13515);
    // A source that states none takes the adapter's.
    CHECK_FALSE(parse_source("ecb-frankfurter:ecb:frankfurter:ECB")->backfill_days.has_value());
}

TEST_CASE("the_fed_is_the_default_address_of_the_constant_maturity_rates", "[config][options]") {
    ores::marketdata::official::config::parser parser;
    std::ostringstream info;
    std::ostringstream error;

    const auto by_default = parser.parse({"ores.marketdata.official"}, info, error);
    REQUIRE(by_default.has_value());
    CHECK(by_default->fred_url == "https://fred.stlouisfed.org");
}

TEST_CASE("the_account_is_empty_until_the_deployment_or_a_person_states_one", "[config][options]") {
    ores::marketdata::official::config::parser parser;
    std::ostringstream info;
    std::ostringstream error;

    // A unit takes the name its environment file states, so the flag states
    // nothing of its own.
    const auto by_default = parser.parse({"ores.marketdata.official"}, info, error);
    REQUIRE(by_default.has_value());
    CHECK(by_default->account.empty());

    // A person running the adapter by hand gives the name here.
    const auto stated = parser.parse(
        {"ores.marketdata.official", "--account", "ores_local_marketdata_official_user"},
        info,
        error);
    REQUIRE(stated.has_value());
    CHECK(stated->account == "ores_local_marketdata_official_user");
}

TEST_CASE("the_treasury_format_is_a_setting_with_the_export_by_default", "[config][options]") {
    ores::marketdata::official::config::parser parser;
    std::ostringstream info;
    std::ostringstream error;

    // A deployment that says nothing reads the export, the shape the publisher has served for
    // years.
    const auto by_default = parser.parse({"ores.marketdata.official"}, info, error);
    REQUIRE(by_default.has_value());
    CHECK(by_default->treasury_format == "csv");

    // The publisher's next shape is chosen here, so moving to it is a change to this setting.
    const auto chosen =
        parser.parse({"ores.marketdata.official", "--treasury-format", "api"}, info, error);
    REQUIRE(chosen.has_value());
    CHECK(chosen->treasury_format == "api");
}
