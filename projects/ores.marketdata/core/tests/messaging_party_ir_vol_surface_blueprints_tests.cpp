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
#include "ores.marketdata.core/messaging/party_ir_vol_surface_blueprints.hpp"
#include "ores.testing/uuid_of.hpp"
#include "party_blueprint_fixture.hpp"
#include <catch2/catch_test_macros.hpp>
#include <string>
#include <vector>

namespace {

using ores::marketdata::messaging::ir_surface_blueprints;
using ores::marketdata::messaging::party_ir_surface_holdings;
using ores::marketdata::messaging::plan_party_ir_vol_surfaces;

using ores::marketdata::tests::market_series_row;
using ores::marketdata::tests::system_party;
using ores::testing::uuid_of;

const auto ir_acme_uk = uuid_of("00000000-0000-4000-8000-0000000000a2");
const auto ir_blueprint_id = uuid_of("00000000-0000-4000-8000-0000000000c1");
const auto ir_output_id = uuid_of("00000000-0000-4000-8000-0000000000d1");
const auto ir_quotes_id = uuid_of("00000000-0000-4000-8000-0000000000e1");
const std::string ir_quotes_uri = "oresmd://ir/USD?type=series&instrument=swaption&quote=rate_nvol";
const std::string ir_surface_uri = ir_quotes_uri + "&quote_tag=SURFACE-USD";

ir_surface_blueprints usd_swaption() {
    ores::refdata::domain::ir_vol_surface_blueprint blueprint;
    blueprint.version = 3;
    blueprint.id = ir_blueprint_id;
    blueprint.output_series_id = ir_output_id;
    blueprint.party_id = system_party;
    blueprint.name = "USD-SWAPTION";
    blueprint.currency_code = "USD";
    blueprint.volatility_type = "nvol";
    blueprint.smile_model = "normal_essvi";
    blueprint.expiry_interpolation = "linear_total_variance";
    blueprint.source_series_id = ir_quotes_id;
    blueprint.output_expiries = "1M,1Y";
    blueprint.output_terms = "5Y";
    blueprint.output_strike_levels = "-1,ATM,+1";

    ir_surface_blueprints system;
    system.blueprints = {blueprint};
    system.series.push_back(
        market_series_row(ir_quotes_id, system_party, ir_quotes_uri, "orestudio"));
    system.series.push_back(
        market_series_row(ir_output_id, system_party, ir_surface_uri, "orestudio"));
    return system;
}

}

TEST_CASE("a party's interest rate blueprint reads its own delivered swaption quotes",
          "[party_ir_surfaces]") {
    const auto own_quotes = uuid_of("00000000-0000-4000-8000-0000000000a9");
    party_ir_surface_holdings acme;
    acme.party_id = ir_acme_uk;
    acme.series = {market_series_row(own_quotes, ir_acme_uk, ir_quotes_uri, "orestudio")};

    const auto plan = plan_party_ir_vol_surfaces(usd_swaption(), acme);

    REQUIRE(plan.waiting.empty());
    REQUIRE(plan.blueprints_to_write.size() == 1);
    const auto& copy = plan.blueprints_to_write.front();
    CHECK(copy.party_id == ir_acme_uk);
    CHECK(copy.id != ir_blueprint_id);
    CHECK(copy.name == "USD-SWAPTION");
    CHECK(copy.currency_code == "USD");
    CHECK(copy.smile_model == "normal_essvi");
    CHECK(copy.expiry_interpolation == "linear_total_variance");
    CHECK(copy.output_expiries == "1M,1Y");
    CHECK(copy.output_terms == "5Y");
    CHECK(copy.output_strike_levels == "-1,ATM,+1");
    CHECK(copy.source_series_id == own_quotes);
    CHECK(copy.version == 0);

    // The surface the copy writes is the party's own series of the system's surface.
    REQUIRE(plan.series_to_write.size() == 1);
    const auto& surface = plan.series_to_write.front();
    CHECK(surface.party_id == ir_acme_uk);
    CHECK(surface.id == copy.output_series_id);
    CHECK(surface.id != ir_output_id);
    CHECK(surface.oresmd_uri == ir_surface_uri);
    CHECK(surface.provider_code == "orestudio");
    CHECK(surface.derivation_kind == "OBSERVED");

    REQUIRE(plan.ready.size() == 1);
    CHECK(plan.ready.front().blueprint_id == copy.id);
    CHECK(plan.ready.front().quote_series_id == own_quotes);
    CHECK(plan.ready.front().name == "USD-SWAPTION");
}

TEST_CASE("a party's interest rate blueprint reads the first vendor it holds before the derived "
          "source",
          "[party_ir_surfaces]") {
    const auto derived = uuid_of("00000000-0000-4000-8000-0000000000b1");
    const auto ice = uuid_of("00000000-0000-4000-8000-0000000000b2");
    const auto tradeweb = uuid_of("00000000-0000-4000-8000-0000000000b3");
    const auto bloomberg = uuid_of("00000000-0000-4000-8000-0000000000b4");
    party_ir_surface_holdings acme;
    acme.party_id = ir_acme_uk;
    acme.series = {market_series_row(derived, ir_acme_uk, ir_quotes_uri, "orestudio"),
                   market_series_row(tradeweb, ir_acme_uk, ir_quotes_uri, "tradeweb"),
                   market_series_row(ice, ir_acme_uk, ir_quotes_uri, "ice")};

    // ICE comes before Tradeweb, and any vendor before the derived source.
    const auto without_bloomberg = plan_party_ir_vol_surfaces(usd_swaption(), acme);
    REQUIRE(without_bloomberg.blueprints_to_write.size() == 1);
    CHECK(without_bloomberg.blueprints_to_write.front().source_series_id == ice);
    REQUIRE(without_bloomberg.ready.size() == 1);
    CHECK(without_bloomberg.ready.front().quote_series_id == ice);

    acme.series.push_back(market_series_row(bloomberg, ir_acme_uk, ir_quotes_uri, "bloomberg"));
    const auto with_bloomberg = plan_party_ir_vol_surfaces(usd_swaption(), acme);
    REQUIRE(with_bloomberg.blueprints_to_write.size() == 1);
    CHECK(with_bloomberg.blueprints_to_write.front().source_series_id == bloomberg);

    // A vendor's series of another item does not count.
    party_ir_surface_holdings other;
    other.party_id = ir_acme_uk;
    other.series = {market_series_row(derived, ir_acme_uk, ir_quotes_uri, "orestudio"),
                    market_series_row(bloomberg, ir_acme_uk, ir_surface_uri, "bloomberg")};
    const auto derived_only = plan_party_ir_vol_surfaces(usd_swaption(), other);
    REQUIRE(derived_only.blueprints_to_write.size() == 1);
    CHECK(derived_only.blueprints_to_write.front().source_series_id == derived);

    // A vendor the house does not rank is never chosen.
    party_ir_surface_holdings unranked;
    unranked.party_id = ir_acme_uk;
    unranked.series = {
        market_series_row(derived, ir_acme_uk, ir_quotes_uri, "orestudio"),
        market_series_row(
            uuid_of("00000000-0000-4000-8000-0000000000b5"), ir_acme_uk, ir_quotes_uri, "reuters")};
    const auto unranked_plan = plan_party_ir_vol_surfaces(usd_swaption(), unranked);
    REQUIRE(unranked_plan.blueprints_to_write.size() == 1);
    CHECK(unranked_plan.blueprints_to_write.front().source_series_id == derived);

    // Once the vendor blueprint is held, a second plan writes nothing and reads the vendor.
    acme.blueprint_ids.insert(with_bloomberg.blueprints_to_write.front().id);
    acme.series.push_back(market_series_row(
        with_bloomberg.series_to_write.front().id, ir_acme_uk, ir_surface_uri, "orestudio"));
    const auto again = plan_party_ir_vol_surfaces(usd_swaption(), acme);
    CHECK(again.blueprints_to_write.empty());
    CHECK(again.series_to_write.empty());
    REQUIRE(again.ready.size() == 1);
    CHECK(again.ready.front().quote_series_id == bloomberg);
}

TEST_CASE("a blueprint whose quotes have not reached the party waits and writes nothing",
          "[party_ir_surfaces]") {
    party_ir_surface_holdings acme;
    acme.party_id = ir_acme_uk;

    const auto plan = plan_party_ir_vol_surfaces(usd_swaption(), acme);

    CHECK(plan.blueprints_to_write.empty());
    CHECK(plan.series_to_write.empty());
    CHECK(plan.ready.empty());
    REQUIRE(plan.waiting.size() == 1);
    CHECK(plan.waiting.front() ==
          "USD-SWAPTION: no vendor or orestudio series of " + ir_quotes_uri);
}

TEST_CASE("a party that already holds its blueprint is planned no row twice",
          "[party_ir_surfaces]") {
    const auto own_quotes = uuid_of("00000000-0000-4000-8000-0000000000a9");
    party_ir_surface_holdings acme;
    acme.party_id = ir_acme_uk;
    acme.series = {market_series_row(own_quotes, ir_acme_uk, ir_quotes_uri, "orestudio")};
    const auto first = plan_party_ir_vol_surfaces(usd_swaption(), acme);
    REQUIRE(first.blueprints_to_write.size() == 1);

    acme.blueprint_ids.insert(first.blueprints_to_write.front().id);
    acme.series.push_back(market_series_row(
        first.series_to_write.front().id, ir_acme_uk, ir_surface_uri, "orestudio"));
    const auto second = plan_party_ir_vol_surfaces(usd_swaption(), acme);

    CHECK(second.blueprints_to_write.empty());
    CHECK(second.series_to_write.empty());
    REQUIRE(second.ready.size() == 1);
    CHECK(second.ready.front().blueprint_id == first.blueprints_to_write.front().id);
    CHECK(second.ready.front().quote_series_id == own_quotes);
}
