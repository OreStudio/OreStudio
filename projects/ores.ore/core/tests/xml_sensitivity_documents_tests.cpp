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
#include "ores.ore.core/xml/binding.hpp"
#include "ores.ore.core/xml/generated/sensitivity_analysis.hpp"
#include "ores.ore.core/xml/sensitivity_documents.hpp"
#include "test_suite.hpp"
#include <catch2/catch_test_macros.hpp>
#include <stdexcept>
#include <string>

/**
 * @file xml_sensitivity_documents_tests.cpp
 * @brief The sensitivity and simulation documents written for one run.
 *
 * The sensitivity document is bound with the binding generated from ORE's
 * schema, so a document the schema does not describe fails here rather than in
 * the engine.
 */

namespace {

using namespace ores::logging;
using ores::ore::xml::factor_family;
using ores::ore::xml::parse_sensitivity_targets;
using ores::ore::xml::sensitivity_targets;
using ores::ore::xml::write_sensitivity_documents;
namespace sa = ores::ore::xml::generated::sensitivity_analysis;

const std::string sensitivity_documents_tags("[ore][xml][sensitivity_documents]");

// Two currencies, one index, one FX surface, one cap/floor surface; the second configuration builds
// only the GBP curve, so a run on it must not reach the others.
constexpr std::string_view todays_market = R"(<TodaysMarket>
  <Configuration id="default">
    <DiscountingCurvesId>default</DiscountingCurvesId>
    <IndexForwardingCurvesId>default</IndexForwardingCurvesId>
    <FxVolatilitiesId>default</FxVolatilitiesId>
    <CapFloorVolatilitiesId>default</CapFloorVolatilitiesId>
  </Configuration>
  <Configuration id="narrow">
    <DiscountingCurvesId>narrow</DiscountingCurvesId>
  </Configuration>
  <DiscountingCurves id="default">
    <DiscountingCurve currency="GBP">Yield/GBP/GBP-SONIA</DiscountingCurve>
    <DiscountingCurve currency="USD">Yield/USD/USD-SOFR</DiscountingCurve>
  </DiscountingCurves>
  <DiscountingCurves id="narrow">
    <DiscountingCurve currency="GBP">Yield/GBP/GBP-SONIA</DiscountingCurve>
  </DiscountingCurves>
  <IndexForwardingCurves id="default">
    <Index name="GBP-SONIA">Yield/GBP/GBP-SONIA</Index>
  </IndexForwardingCurves>
  <FxVolatilities id="default">
    <FxVolatility pair="EURUSD">FXVolatility/EUR/USD/EURUSD</FxVolatility>
  </FxVolatilities>
  <CapFloorVolatilities id="default">
    <CapFloorVolatility key="GBP-SONIA">CapFloorVolatility/GBP/GBP_SONIA_CF_N</CapFloorVolatility>
  </CapFloorVolatilities>
</TodaysMarket>)";

// A book of one GBP swap on SONIA and one USD cash flow.
constexpr std::string_view portfolio = R"(<Portfolio>
  <Trade id="swap"><SwapData><LegData><Currency>GBP</Currency>
    <FloatingLegData><Index>GBP-SONIA</Index></FloatingLegData></LegData></SwapData></Trade>
  <Trade id="cash"><CashflowData><Currency>USD</Currency></CashflowData></Trade>
</Portfolio>)";

sa::sensitivityanalysis bound_sensitivity(const std::string& text) {
    sa::sensitivityanalysis record;
    const auto result =
        ores::ore::xml::binder::bind(sa::sensitivity_analysis_document(), text, &record);
    INFO(text);
    REQUIRE(result.has_value());
    return record;
}

}

TEST_CASE("a_delta_run_shifts_only_the_curves", sensitivity_documents_tags) {
    auto lg(make_logger(test_suite));
    const auto docs = write_sensitivity_documents(
        todays_market,
        portfolio,
        "default",
        "GBP",
        sensitivity_targets{.families = {factor_family::discount_curve, factor_family::index_curve},
                            .gamma = false});
    const auto doc = bound_sensitivity(docs.sensitivity);

    REQUIRE(doc.discount_curves.discount_curve.size() == 2);
    CHECK(doc.discount_curves.discount_curve[0].ccy == "GBP");
    CHECK(doc.discount_curves.discount_curve[1].ccy == "USD");
    CHECK(doc.discount_curves.discount_curve[0].shift_tenors ==
          "1M,3M,6M,1Y,2Y,3Y,5Y,7Y,10Y,15Y,20Y,30Y");
    REQUIRE(doc.index_curves.index_curve.size() == 1);
    CHECK(doc.index_curves.index_curve[0].index == "GBP-SONIA");
    CHECK(doc.fx_spots.fx_spot.empty());
    CHECK(doc.fx_volatilities.fx_volatility.empty());
    CHECK(docs.sensitivity.find("<ComputeGamma>false</ComputeGamma>") != std::string::npos);
    CHECK(docs.sensitivity.find("ParConversion") == std::string::npos);
}

TEST_CASE("a_vega_run_shifts_only_the_surfaces_today's_market_builds", sensitivity_documents_tags) {
    auto lg(make_logger(test_suite));
    const auto docs = write_sensitivity_documents(
        todays_market,
        portfolio,
        "default",
        "GBP",
        sensitivity_targets{
            .families = {factor_family::fx_volatility, factor_family::swaption_volatility}});
    const auto doc = bound_sensitivity(docs.sensitivity);

    CHECK(doc.discount_curves.discount_curve.empty());
    REQUIRE(doc.fx_volatilities.fx_volatility.size() == 1);
    CHECK(doc.fx_volatilities.fx_volatility[0].ccypair == "EURUSD");
    CHECK(doc.swaption_volatilities.swaption_volatility.empty());
}

TEST_CASE("fx_spots_are_quoted_against_the_base_currency", sensitivity_documents_tags) {
    auto lg(make_logger(test_suite));
    const auto docs = write_sensitivity_documents(
        todays_market,
        portfolio,
        "default",
        "GBP",
        sensitivity_targets{.families = {factor_family::fx_spot}, .gamma = true});
    const auto doc = bound_sensitivity(docs.sensitivity);

    REQUIRE(doc.fx_spots.fx_spot.size() == 1);
    CHECK(doc.fx_spots.fx_spot[0].ccypair == "USDGBP");
    CHECK(docs.sensitivity.find("<ComputeGamma>true</ComputeGamma>") != std::string::npos);
}

TEST_CASE("the_simulation_market_holds_what_the_configuration_builds", sensitivity_documents_tags) {
    auto lg(make_logger(test_suite));
    const auto wide = write_sensitivity_documents(todays_market, portfolio, "default", "GBP", {});
    CHECK(wide.simulation.find("<Currency>USD</Currency>") != std::string::npos);
    CHECK(wide.simulation.find("<Index>GBP-SONIA</Index>") != std::string::npos);
    CHECK(wide.simulation.find("<CurrencyPair>EURUSD</CurrencyPair>") != std::string::npos);

    const auto narrow = write_sensitivity_documents(
        todays_market,
        portfolio,
        "narrow",
        "GBP",
        sensitivity_targets{.families = {factor_family::discount_curve}});
    CHECK(narrow.simulation.find("<Currency>USD</Currency>") == std::string::npos);
    CHECK(narrow.simulation.find("<Index>") == std::string::npos);
    CHECK(bound_sensitivity(narrow.sensitivity).discount_curves.discount_curve.size() == 1);
}

TEST_CASE("a_factor_no_trade_names_is_not_shifted", sensitivity_documents_tags) {
    auto lg(make_logger(test_suite));
    constexpr std::string_view gbp_only =
        R"(<Portfolio><Trade id="t"><Currency>GBP</Currency></Trade></Portfolio>)";
    const auto docs =
        write_sensitivity_documents(todays_market,
                                    gbp_only,
                                    "default",
                                    "GBP",
                                    sensitivity_targets{.families = {factor_family::discount_curve,
                                                                     factor_family::index_curve,
                                                                     factor_family::fx_spot}});
    const auto doc = bound_sensitivity(docs.sensitivity);

    REQUIRE(doc.discount_curves.discount_curve.size() == 1);
    CHECK(doc.discount_curves.discount_curve[0].ccy == "GBP");
    CHECK(doc.index_curves.index_curve.empty());
    CHECK(doc.fx_spots.fx_spot.empty());
    CHECK(docs.simulation.find("<Currency>USD</Currency>") != std::string::npos);
}

TEST_CASE("a_configuration_today's_market_lacks_is_refused", sensitivity_documents_tags) {
    auto lg(make_logger(test_suite));
    CHECK_THROWS_AS(write_sensitivity_documents(todays_market, portfolio, "intraday", "GBP", {}),
                    std::invalid_argument);
}

TEST_CASE("a_cap_floor_surface_is_shifted_on_the_index_it_is_keyed_by",
          sensitivity_documents_tags) {
    auto lg(make_logger(test_suite));
    const auto docs = write_sensitivity_documents(
        todays_market,
        portfolio,
        "default",
        "GBP",
        sensitivity_targets{.families = {factor_family::cap_floor_volatility}});
    const auto doc = bound_sensitivity(docs.sensitivity);

    REQUIRE(doc.cap_floor_volatilities.cap_floor_volatility.size() == 1);
    CHECK(doc.cap_floor_volatilities.cap_floor_volatility[0].key == "GBP-SONIA");
    CHECK(doc.cap_floor_volatilities.cap_floor_volatility[0].index == "GBP-SONIA");
}

TEST_CASE("a_run_without_a_base_currency_is_refused", sensitivity_documents_tags) {
    auto lg(make_logger(test_suite));
    CHECK_THROWS_AS(
        write_sensitivity_documents(todays_market,
                                    portfolio,
                                    "default",
                                    "",
                                    sensitivity_targets{.families = {factor_family::fx_spot}}),
        std::invalid_argument);
}

TEST_CASE("a_definition's_targets_are_read_by_section_name", sensitivity_documents_tags) {
    auto lg(make_logger(test_suite));
    const auto targets = parse_sensitivity_targets("DiscountCurves, FxSpots,Gamma");
    CHECK(targets.families ==
          std::set<factor_family>{factor_family::discount_curve, factor_family::fx_spot});
    CHECK(targets.gamma);
    CHECK(parse_sensitivity_targets("").families.empty());
    CHECK_THROWS_AS(parse_sensitivity_targets("DiscountCurves,Theta"), std::invalid_argument);
}
