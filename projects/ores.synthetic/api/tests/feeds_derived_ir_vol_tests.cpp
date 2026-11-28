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
 * this program; if not, write to the Free Software Foundation, Inc., 51
 * Franklin Street, Fifth Floor, Boston, MA 02110-1301, USA.
 *
 */
#include "ores.synthetic.api/feeds/derived_ir_vol.hpp"
#include <boost/uuid/uuid_io.hpp>
#include <catch2/catch_approx.hpp>
#include <catch2/catch_test_macros.hpp>
#include <string>
#include <vector>

using namespace ores::synthetic::feed;

TEST_CASE("a derived interest rate quote names its currency, expiry, term and strike",
          "[derived_ir_vol]") {
    const derived_ir_quote_id id{.ccy = "USD", .expiry = "1Y", .term = "5Y", .strike = "ATM"};
    CHECK(derived_ir_external_id(id) == "USD/1Y/5Y/ATM");

    const auto parsed = parse_derived_ir_external_id(derived_ir_external_id(id));
    REQUIRE(parsed);
    CHECK(*parsed == id);

    // A decade of years is a tenor, and a wing is a level of the ladder.
    const derived_ir_quote_id wing{.ccy = "GBP", .expiry = "10Y", .term = "30Y", .strike = "-2"};
    CHECK(derived_ir_external_id(wing) == "GBP/10Y/30Y/-2");
    CHECK(parse_derived_ir_external_id("GBP/10Y/30Y/-2") == wing);
}

TEST_CASE("a vendor id outside the derived source's notation is refused", "[derived_ir_vol]") {
    // A strike the ladder does not quote, a label that is no tenor, and a field too few or too
    // many: each is refused by name rather than guessed at.
    CHECK_FALSE(parse_derived_ir_external_id("USD/1Y/5Y/50"));
    CHECK_FALSE(parse_derived_ir_external_id("USD/1Y/5Y/"));
    CHECK_FALSE(parse_derived_ir_external_id("USD/1Y/5Y"));
    CHECK_FALSE(parse_derived_ir_external_id("USD/1Y/5Y/ATM/1"));
    CHECK_FALSE(parse_derived_ir_external_id("USD/SPOT/5Y/ATM"));
    CHECK_FALSE(parse_derived_ir_external_id("USD/1Y/SWAP/ATM"));
    CHECK_FALSE(parse_derived_ir_external_id(""));
    CHECK_FALSE(parse_derived_ir_external_id("/1Y/5Y/ATM"));
}

TEST_CASE("the strike axis is a distance from the money, stated by the label", "[derived_ir_vol]") {
    CHECK(*derived_ir_strike_distance("ATM") == 0.0);
    CHECK(*derived_ir_strike_distance("+1") == 1.0);
    CHECK(*derived_ir_strike_distance("-1") == -1.0);
    CHECK(*derived_ir_strike_distance("+2") == 2.0);
    CHECK(*derived_ir_strike_distance("-2") == -2.0);
    CHECK_FALSE(derived_ir_strike_distance("+3"));
    CHECK_FALSE(derived_ir_strike_distance(""));
}

TEST_CASE("an expiry ladder is ordered by length, and a label that is no tenor is left out",
          "[derived_ir_vol]") {
    const std::vector<std::string> labels{"10Y", "1Y", "3M", "BAD", "12M", ""};
    const auto ladder = derived_ir_expiry_ladder(labels);
    REQUIRE(ladder.size() == 4);
    // 12M and 1Y are one length, ordered by label.
    CHECK(ladder[0] == "3M");
    CHECK(ladder[1] == "12M");
    CHECK(ladder[2] == "1Y");
    CHECK(ladder[3] == "10Y");
}

TEST_CASE("a derived interest rate series states the method the kind table declares",
          "[derived_ir_vol]") {
    // The declaration is the class's, and the source keeps no copy of it: the code, the version
    // and the identifier are read through.
    CHECK(ir_vol_derivation().code == "IR_VOL_DERIVATION");
    CHECK(ir_vol_derivation().version == 1);
    CHECK(ir_vol_derivation().asset_class == "interest_rates");
    CHECK(ir_vol_derivation().transform ==
          ores::analytics::quant::math::volatility_transform::difference);

    // The identifier a stored series carries must not move, or the series it wrote become
    // unreadable as a statement of how they were made.
    CHECK(boost::uuids::to_string(derived_ir_method_id()) ==
          "2869a43f-2202-5b12-9e30-cfd8d5df3500");
}

TEST_CASE("a currency and term's series, and one quote in it, are the URIs the store reads",
          "[derived_ir_vol]") {
    CHECK(derived_ir_series_uri("USD", "5Y") ==
          "oresmd://ir/USD?type=series&instrument=swaption&quote=rate_nvol&term=5Y");
    CHECK(derived_ir_quote_uri({.ccy = "USD", .expiry = "1Y", .term = "5Y", .strike = "ATM"}) ==
          "oresmd://ir/USD?type=quote&instrument=swaption&quote=rate_nvol&expiry=1Y&term=5Y"
          "&strike_level=ATM");
}
