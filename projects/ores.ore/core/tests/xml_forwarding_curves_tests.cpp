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
#include "ores.ore.core/domain/curve_configuration_projection.hpp"
#include "ores.ore.core/domain/todays_market_projection.hpp"
#include "ores.ore.core/xml/forwarding_curves.hpp"
#include <boost/uuid/random_generator.hpp>
#include <algorithm>
#include <catch2/catch_test_macros.hpp>
#include <string>

namespace {

const std::string forwarding_curves_test_suite("ores::ore::core::tests");
const std::string forwarding_curves_tags("[ore][forwarding_curves]");

const std::string market_data = "# published by the party\n"
                                "2026-11-17 DISCOUNT/RATE/GBP/GBP-LIBOR-3M/2Y 0.91\n"
                                "2026-11-17 DISCOUNT/RATE/GBP/GBP-LIBOR-3M/12M 0.96\n"
                                "2026-11-17 DISCOUNT/RATE/GBP/GBP-SONIA/12M 0.95\n"
                                "2026-11-17 DISCOUNT/RATE/SEK/SEK-STIBOR-3M/12M 0.97\n"
                                "2026-11-17 DISCOUNT/RATE/GBP/GBP-SARON/12M 0.99\n"
                                "2026-11-17 DISCOUNT/RATE/GBP/12M 0.94\n"
                                "2026-11-17 FX/RATE/EUR/GBP 0.87\n";

ores::ore::xml::input_files package() {
    ores::ore::xml::input_files files;
    files["ore.xml"] = R"(<ORE>
  <Setup>
    <Parameter name="asofDate">2026-11-17</Parameter>
    <Parameter name="conventionsFile">conventions.xml</Parameter>
    <Parameter name="curveConfigFile">curveconfig.xml</Parameter>
    <Parameter name="marketConfigFile">todaysmarket.xml</Parameter>
  </Setup>
  <Analytics>
    <Analytic type="npv"><Parameter name="active">Y</Parameter></Analytic>
  </Analytics>
</ORE>)";
    files["conventions.xml"] =
        "<Conventions><Zero><Id>GBP-ZERO-TENOR-BASED</Id><TenorBased>Y</TenorBased>"
        "<DayCounter>A365</DayCounter><TenorCalendar>UK</TenorCalendar></Zero>"
        "<OvernightIndex><Id>GBP-SONIA</Id></OvernightIndex></Conventions>";
    files["curveconfig.xml"] = "<CurveConfiguration><YieldCurves/></CurveConfiguration>";
    files["todaysmarket.xml"] = R"(<TodaysMarket>
  <Configuration id="default"><IndexForwardingCurvesId>default</IndexForwardingCurvesId></Configuration>
  <IndexForwardingCurves id="default"><Index name="GBP-SONIA">Yield/GBP/GBP1D</Index></IndexForwardingCurves>
</TodaysMarket>)";
    return files;
}

std::vector<std::string> forwarded(const ores::ore::xml::input_files& files) {
    const auto market =
        ores::ore::domain::todays_market_projection::read(files.at("todaysmarket.xml"));
    std::vector<std::string> out;
    for (const auto& c : market.index_forwarding_curves)
        for (const auto& i : c.index)
            out.push_back(i.name + "=" + i.value);
    return out;
}

std::vector<std::string> curve_ids(const ores::ore::xml::input_files& files) {
    const auto curves =
        ores::ore::domain::curve_configuration_projection::read(files.at("curveconfig.xml"));
    std::vector<std::string> out;
    for (const auto& y : curves.yield_curves.yield_curve)
        out.push_back(y.curve_id);
    return out;
}

}

TEST_CASE("a_market_publishes_each_curve_its_discount_factors_name", forwarding_curves_tags) {
    auto lg(ores::logging::make_logger(forwarding_curves_test_suite));
    const auto curves = ores::ore::xml::published_curves(market_data);
    REQUIRE(curves.size() == 4);
    CHECK(curves[0].name == "GBP-LIBOR-3M");
    CHECK(curves[0].currency == "GBP");
    CHECK(curves[0].quotes == std::vector<std::string>{"DISCOUNT/RATE/GBP/GBP-LIBOR-3M/12M",
                                                       "DISCOUNT/RATE/GBP/GBP-LIBOR-3M/2Y"});
    CHECK(curves[1].name == "GBP-SARON");
    CHECK(curves[2].name == "GBP-SONIA");
    CHECK(curves[3].name == "SEK-STIBOR-3M");
}

TEST_CASE("a_published_curve_the_todays_market_does_not_store_is_left_out",
          forwarding_curves_tags) {
    auto lg(ores::logging::make_logger(forwarding_curves_test_suite));
    const auto input = package();

    SECTION("the portfolio does not name it") {
        CHECK(ores::ore::xml::name_forwarding_curves(input, market_data, "<Trade/>") == input);
    }
    SECTION("the portfolio names it") {
        CHECK(ores::ore::xml::name_forwarding_curves(
                  input, market_data, "<Index>GBP-LIBOR-3M</Index>") == input);
    }
    SECTION("the portfolio names a curve whose name is no index") {
        CHECK(ores::ore::xml::name_forwarding_curves(
                  input, market_data, "<ReferenceCurveId>GBP-SARON</ReferenceCurveId>") == input);
    }
}

TEST_CASE("a_term_rate_is_forwarded_on_its_overnight_index_curve", forwarding_curves_tags) {
    auto lg(ores::logging::make_logger(forwarding_curves_test_suite));
    const auto input = package();

    const auto out = ores::ore::xml::name_forwarding_curves(
        input, "", "<Index>GBP-SONIA-3M</Index><Index>GBP-SONIA-12M</Index>");
    CHECK(forwarded(out) == std::vector<std::string>{"GBP-SONIA=Yield/GBP/GBP1D",
                                                     "GBP-SONIA-12M=Yield/GBP/GBP1D",
                                                     "GBP-SONIA-3M=Yield/GBP/GBP1D"});
    CHECK(out.at("curveconfig.xml") == input.at("curveconfig.xml"));

    SECTION("a term of an index that is not overnight is not forwarded") {
        auto ibor = input;
        ibor["todaysmarket.xml"] = R"(<TodaysMarket>
  <Configuration id="default"><IndexForwardingCurvesId>default</IndexForwardingCurvesId></Configuration>
  <IndexForwardingCurves id="default"><Index name="GBP-LIBOR-3M">Yield/GBP/GBP-LIBOR-3M</Index></IndexForwardingCurves>
</TodaysMarket>)";
        const auto other =
            ores::ore::xml::name_forwarding_curves(ibor, "", "<Index>GBP-LIBOR-3M-6M</Index>");
        CHECK(other == ibor);
    }
    SECTION("a name that only starts like a term rate is not one") {
        const auto other = ores::ore::xml::name_forwarding_curves(
            input, "", "<Index>GBP-SONIA-3MX</Index><Index>GBP-SONIA-M</Index>");
        CHECK(other == input);
    }
}

TEST_CASE("a_published_curve_the_todays_market_forwards_is_built", forwarding_curves_tags) {
    auto lg(ores::logging::make_logger(forwarding_curves_test_suite));
    auto input = package();
    input["todaysmarket.xml"] = R"(<TodaysMarket>
  <Configuration id="default"><IndexForwardingCurvesId>default</IndexForwardingCurvesId></Configuration>
  <IndexForwardingCurves id="default"><Index name="GBP-SONIA">Yield/GBP/GBP1D</Index><Index name="GBP-LIBOR-3M">Yield/GBP/GBP-LIBOR-3M</Index></IndexForwardingCurves>
</TodaysMarket>)";

    const auto out = ores::ore::xml::name_forwarding_curves(input, market_data, "<Trade/>");
    CHECK(forwarded(out) == std::vector<std::string>{"GBP-SONIA=Yield/GBP/GBP1D",
                                                     "GBP-LIBOR-3M=Yield/GBP/GBP-LIBOR-3M"});
    CHECK(curve_ids(out) == std::vector<std::string>{"GBP-LIBOR-3M"});
    CHECK(out.at("curveconfig.xml").find("DISCOUNT/RATE/GBP/GBP-LIBOR-3M/2Y") != std::string::npos);

    SECTION("a portfolio that names the index adds no second entry or curve") {
        const auto named = ores::ore::xml::name_forwarding_curves(
            input, market_data, "<Index>GBP-LIBOR-3M</Index>");
        CHECK(named == out);
    }
    SECTION("a curve the configuration already builds is left alone") {
        auto built = input;
        built["curveconfig.xml"] = out.at("curveconfig.xml");
        CHECK(ores::ore::xml::name_forwarding_curves(built, market_data, "<Trade/>") == built);
    }
}

namespace {

const std::string discount_market_data = "2026-11-17 DISCOUNT/RATE/HKD/HKD-HIBOR-3M/12M 0.96\n"
                                         "2026-11-17 DISCOUNT/RATE/HKD/HKD-HONIA/12M 0.95\n"
                                         "2026-11-17 DISCOUNT/RATE/HKD/HKD-HONIA/2Y 0.91\n"
                                         "2026-11-17 DISCOUNT/RATE/GBP/GBP-SONIA/12M 0.95\n"
                                         "2026-11-17 DISCOUNT/RATE/SEK/SEK-SWESTR/12M 0.97\n";

ores::ore::xml::input_files discounted_package() {
    auto files = package();
    files["conventions.xml"] =
        "<Conventions>"
        "<Zero><Id>CCY-ZERO-CONVENTIONS-TENOR-BASED</Id><TenorBased>Y</TenorBased>"
        "<DayCounter>A365</DayCounter><TenorCalendar>TARGET</TenorCalendar></Zero>"
        "<OvernightIndex><Id>HKD-HONIA</Id></OvernightIndex>"
        "<OvernightIndex><Id>GBP-SONIA</Id></OvernightIndex>"
        "</Conventions>";
    files["todaysmarket.xml"] = R"(<TodaysMarket>
  <Configuration id="default"><DiscountingCurvesId>ois</DiscountingCurvesId></Configuration>
  <DiscountingCurves id="ois"><DiscountingCurve currency="GBP">Yield/GBP/GBP1D</DiscountingCurve></DiscountingCurves>
</TodaysMarket>)";
    return files;
}

std::vector<std::string> discounted(const ores::ore::xml::input_files& files) {
    const auto market =
        ores::ore::domain::todays_market_projection::read(files.at("todaysmarket.xml"));
    std::vector<std::string> out;
    for (const auto& c : market.discounting_curves)
        for (const auto& d : c.discounting_curve)
            out.push_back(c.id + ":" + d.currency + "=" + d.value);
    return out;
}

}

TEST_CASE("a_currency_the_portfolio_holds_is_discounted_on_its_overnight_curve",
          forwarding_curves_tags) {
    auto lg(ores::logging::make_logger(forwarding_curves_test_suite));
    const auto out = ores::ore::xml::name_discounting_curves(
        discounted_package(),
        discount_market_data,
        "<LegData><Currency>GBP</Currency></LegData><LegData><Currency>HKD</Currency></LegData>");

    CHECK(discounted(out) ==
          std::vector<std::string>{"ois:GBP=Yield/GBP/GBP1D", "ois:HKD=Yield/HKD/HKD-HONIA"});
    CHECK(curve_ids(out) == std::vector<std::string>{"HKD-HONIA"});
    const auto& written = out.at("curveconfig.xml");
    CHECK(written.find("DISCOUNT/RATE/HKD/HKD-HONIA/2Y") != std::string::npos);
    CHECK(written.find("HKD-HIBOR-3M") == std::string::npos);
}

TEST_CASE("an_fx_trade_brings_in_the_currencies_it_buys_and_sells", forwarding_curves_tags) {
    auto lg(ores::logging::make_logger(forwarding_curves_test_suite));
    const auto out = ores::ore::xml::name_discounting_curves(
        discounted_package(),
        discount_market_data,
        "<FxForwardData><BoughtCurrency>HKD</BoughtCurrency>"
        "<SoldCurrency>GBP</SoldCurrency></FxForwardData>");
    CHECK(discounted(out) ==
          std::vector<std::string>{"ois:GBP=Yield/GBP/GBP1D", "ois:HKD=Yield/HKD/HKD-HONIA"});
}

TEST_CASE("a_curve_the_forwarding_step_built_is_discounted_on_without_a_second_copy",
          forwarding_curves_tags) {
    auto lg(ores::logging::make_logger(forwarding_curves_test_suite));
    auto input = discounted_package();
    const auto built = ores::ore::xml::name_discounting_curves(
        input, discount_market_data, "<Currency>HKD</Currency>");
    input["curveconfig.xml"] = built.at("curveconfig.xml");

    const auto out = ores::ore::xml::name_discounting_curves(
        input, discount_market_data, "<Currency>HKD</Currency>");

    CHECK(curve_ids(out) == std::vector<std::string>{"HKD-HONIA"});
    CHECK(discounted(out) ==
          std::vector<std::string>{"ois:GBP=Yield/GBP/GBP1D", "ois:HKD=Yield/HKD/HKD-HONIA"});
}

TEST_CASE("a_currency_is_left_alone_when_no_overnight_curve_answers_it", forwarding_curves_tags) {
    auto lg(ores::logging::make_logger(forwarding_curves_test_suite));
    const auto input = discounted_package();

    SECTION("the market already discounts it") {
        const auto out = ores::ore::xml::name_discounting_curves(
            input, discount_market_data, "<Currency>GBP</Currency>");
        CHECK(out == input);
    }
    SECTION("the party publishes only a curve that is no overnight index") {
        const auto out = ores::ore::xml::name_discounting_curves(
            input,
            "2026-11-17 DISCOUNT/RATE/HKD/HKD-HIBOR-3M/12M 0.96\n",
            "<Currency>HKD</Currency>");
        CHECK(out == input);
    }
    SECTION("the conventions name no overnight index for its curve") {
        const auto out = ores::ore::xml::name_discounting_curves(
            input, discount_market_data, "<Currency>SEK</Currency>");
        CHECK(out == input);
    }
}

TEST_CASE("a_stored_curve_target_names_its_published_discount_series", forwarding_curves_tags) {
    auto lg(ores::logging::make_logger(forwarding_curves_test_suite));
    ores::analytics::messaging::todays_market_document market;
    const auto add_collection = [&](std::string kind) {
        ores::analytics::domain::todays_market_collection c;
        c.id = boost::uuids::random_generator()();
        c.collection = std::move(kind);
        market.collections.push_back(c);
        return c.id;
    };
    const auto forwarding = add_collection("IndexForwardingCurves");
    const auto yield = add_collection("YieldCurves");
    const auto caps = add_collection("CapFloorVolatilities");
    const auto add_entry = [&](boost::uuids::uuid collection, std::string key, std::string target) {
        ores::analytics::domain::todays_market_entry e;
        e.todays_market_collection_id = collection;
        e.key_value = std::move(key);
        e.target = std::move(target);
        market.entries.push_back(e);
    };
    add_entry(forwarding, "GBP-SONIA", "Yield/GBP/GBP1D");
    add_entry(forwarding, "GBP-LIBOR-1M", "Yield/GBP/GBP-LIBOR-1M");
    add_entry(yield, "USD-LIBOR-6M-UNSECURED", "Yield/USD/USD-LIBOR-6M-UNSECURED");
    add_entry(caps, "USD-LIBOR-6M", "CapFloorVolatility/USD/USD_LIBOR_6M_CF_N");
    add_entry(yield, "GBP1D", "Yield/GBP/GBP1D");
    add_entry(yield, "GBP-LIBOR-1M-CURVE", "Yield/GBP/GBP-LIBOR-1M");

    const auto names = ores::ore::xml::curve_names_of(market, {{"Yield/GBP/GBP1D", "zero:GBP1D"}});

    CHECK(names.size() == 3);
    CHECK(names.at("zero:GBP1D") == "GBP-SONIA");
    CHECK(names.at("oresmd://ir/USD?type=series&instrument=discount&quote=rate&curve_id="
                   "USD-LIBOR-6M-UNSECURED") == "USD-LIBOR-6M-UNSECURED");
    CHECK(names.at("oresmd://ir/GBP?type=series&instrument=discount&quote=rate&curve_id="
                   "GBP-LIBOR-1M") == "GBP-LIBOR-1M");
}

TEST_CASE("a_published_curve_the_todays_market_names_as_a_yield_curve_is_built_not_forwarded",
          forwarding_curves_tags) {
    auto lg(ores::logging::make_logger(forwarding_curves_test_suite));
    auto input = package();
    input["todaysmarket.xml"] = R"(<TodaysMarket>
  <Configuration id="default"><IndexForwardingCurvesId>default</IndexForwardingCurvesId><YieldCurvesId>default</YieldCurvesId></Configuration>
  <YieldCurves id="default"><YieldCurve name="GBP-SARON">Yield/GBP/GBP-SARON</YieldCurve></YieldCurves>
  <IndexForwardingCurves id="default"><Index name="GBP-SONIA">Yield/GBP/GBP1D</Index></IndexForwardingCurves>
</TodaysMarket>)";

    const auto out = ores::ore::xml::name_forwarding_curves(
        input, market_data, "<ReferenceCurveId>GBP-SARON</ReferenceCurveId>");
    CHECK(forwarded(out) == std::vector<std::string>{"GBP-SONIA=Yield/GBP/GBP1D"});
    CHECK(curve_ids(out) == std::vector<std::string>{"GBP-SARON"});
}

namespace {

ores::ore::xml::input_files configured_package(const std::string& extra_index,
                                               const std::string& extra_cap) {
    auto files = package();
    files["todaysmarket.xml"] = R"(<TodaysMarket>
  <Configuration id="default"><IndexForwardingCurvesId>fwd</IndexForwardingCurvesId><DiscountingCurvesId>ois</DiscountingCurvesId><CapFloorVolatilitiesId>caps</CapFloorVolatilitiesId></Configuration>
  <IndexForwardingCurves id="fwd"><Index name="GBP-SONIA">Yield/GBP/GBP-SONIA</Index><Index name="GBP-LIBOR-3M">Yield/GBP/GBP-LIBOR-3M</Index>)" +
                                extra_index + R"(</IndexForwardingCurves>
  <DiscountingCurves id="ois"><DiscountingCurve currency="GBP">Yield/GBP/GBP-SONIA</DiscountingCurve></DiscountingCurves>
  <CapFloorVolatilities id="caps"><CapFloorVolatility key="GBP-LIBOR-3M">CapFloorVolatility/GBP/GBP_LIBOR_3M_CF</CapFloorVolatility><CapFloorVolatility currency="GBP">CapFloorVolatility/GBP/GBP_CF</CapFloorVolatility>)" +
                                extra_cap + R"(</CapFloorVolatilities>
</TodaysMarket>)";
    return ores::ore::xml::name_forwarding_curves(files, market_data, "<Trade/>");
}

}

TEST_CASE("a_closed_market_configuration_reports_no_gap", forwarding_curves_tags) {
    auto lg(ores::logging::make_logger(forwarding_curves_test_suite));

    CHECK(ores::ore::xml::configuration_gaps(configured_package("", "")).empty());
}

TEST_CASE("a_market_configuration_gap_names_the_object_and_what_it_lacks", forwarding_curves_tags) {
    auto lg(ores::logging::make_logger(forwarding_curves_test_suite));

    SECTION("a cap surface on an index the configuration does not forward") {
        const auto gaps = ores::ore::xml::configuration_gaps(configured_package(
            "",
            R"(<CapFloorVolatility key="GBP-LIBOR-6M">CapFloorVolatility/GBP/GBP_LIBOR_6M_CF</CapFloorVolatility>)"));
        CHECK(gaps ==
              std::vector<ores::ore::xml::configuration_gap>{
                  {"CapFloorVolatility GBP-LIBOR-6M", "the forwarding entry of GBP-LIBOR-6M"}});
    }
    SECTION("an index forwarded on a curve the configuration does not build") {
        const auto gaps = ores::ore::xml::configuration_gaps(configured_package(
            R"(<Index name="GBP-LIBOR-12M">Yield/GBP/GBP-LIBOR-12M</Index>)", ""));
        CHECK(gaps == std::vector<ores::ore::xml::configuration_gap>{
                          {"Index GBP-LIBOR-12M", "the yield curve GBP-LIBOR-12M"}});
    }
    SECTION("a yield curve entry on a curve the configuration does not build") {
        auto input = configured_package("", "");
        auto& market = input["todaysmarket.xml"];
        const std::string configuration = "<CapFloorVolatilitiesId>caps</CapFloorVolatilitiesId>";
        const auto at = market.find(configuration);
        REQUIRE(at != std::string::npos);
        market.insert(at + configuration.size(), "<YieldCurvesId>refs</YieldCurvesId>");
        const auto end = market.find("</TodaysMarket>");
        market.insert(end,
                      "<YieldCurves id=\"refs\"><YieldCurve name=\"GBP-BOND-REF\">"
                      "Yield/GBP/GBP-BOND-REF</YieldCurve></YieldCurves>\n");
        CHECK(ores::ore::xml::configuration_gaps(input) ==
              std::vector<ores::ore::xml::configuration_gap>{
                  {"YieldCurve GBP-BOND-REF", "the yield curve GBP-BOND-REF"}});
    }
    SECTION("a currency discounted on a curve the configuration does not build") {
        auto input = configured_package("", "");
        auto& market = input["todaysmarket.xml"];
        const std::string discounted = "<DiscountingCurve currency=\"GBP\">Yield/GBP/GBP-SONIA<";
        const auto at = market.find(discounted);
        REQUIRE(at != std::string::npos);
        market.replace(
            at, discounted.size(), "<DiscountingCurve currency=\"GBP\">Yield/GBP/GBP1D<");
        CHECK(ores::ore::xml::configuration_gaps(input) ==
              std::vector<ores::ore::xml::configuration_gap>{
                  {"DiscountingCurve GBP", "the yield curve GBP1D"}});
    }
}

TEST_CASE("a_package_without_a_market_configuration_reports_no_gap", forwarding_curves_tags) {
    auto lg(ores::logging::make_logger(forwarding_curves_test_suite));
    auto input = package();
    input.erase("todaysmarket.xml");

    CHECK(ores::ore::xml::configuration_gaps(input).empty());
}

TEST_CASE("a_market_with_no_default_configuration_reads_the_collections_named_default",
          forwarding_curves_tags) {
    auto lg(ores::logging::make_logger(forwarding_curves_test_suite));
    auto input = package();
    input["todaysmarket.xml"] = R"(<TodaysMarket>
  <CapFloorVolatilities id="default"><CapFloorVolatility key="GBP-LIBOR-6M">CapFloorVolatility/GBP/GBP_LIBOR_6M_CF</CapFloorVolatility></CapFloorVolatilities>
</TodaysMarket>)";

    CHECK(ores::ore::xml::configuration_gaps(input) ==
          std::vector<ores::ore::xml::configuration_gap>{
              {"CapFloorVolatility GBP-LIBOR-6M", "the forwarding entry of GBP-LIBOR-6M"}});
}
