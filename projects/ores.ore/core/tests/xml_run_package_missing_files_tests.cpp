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
#include "ores.ore.core/xml/run_package.hpp"
#include <catch2/catch_test_macros.hpp>
#include <map>
#include <optional>
#include <string>

/**
 * @file xml_run_package_missing_files_tests.cpp
 * @brief What a package owes the run document it carries.
 */

namespace {

const std::string run_package_missing_files_test_suite("ores::ore::core::tests");
const std::string run_package_missing_files_tags("[ore][run_package]");

using ores::ore::xml::file_role;

// The roles the reporting file types state for the parameters these documents use.
ores::ore::xml::file_roles roles() {
    return {
        {{"", "conventionsFile"}, file_role::input},
        {{"", "marketDataFile"}, file_role::input},
        {{"npv", "outputFileName"}, file_role::output},
        {{"sensitivity", "sensitivityConfigFile"}, file_role::input},
        {{"sensitivity", "marketConfigFile"}, file_role::input},
        {{"sensitivity", "scenarioOutputFile"}, file_role::output},
        {{"portfolioDetails", "marketObjectFileName"}, file_role::output},
        {{"portfolioDetails", "riskFactorFileName"}, file_role::output},
        {{"simulation", "cubeFile"}, file_role::output},
        {{"simulation", "simulationConfigFile"}, file_role::input},
        {{"xva", "cubeFile"}, file_role::intermediate},
    };
}

}

TEST_CASE("names_the_files_the_run_document_holds_and_the_input_does_not",
          run_package_missing_files_tags) {
    auto lg(ores::logging::make_logger(run_package_missing_files_test_suite));

    // The sensitivity analytic states a scenario market of its own, and the input
    // set carries the document's configuration but not that file. The engine would
    // stop at it before reading a trade.
    std::map<std::string, std::string> pack;
    pack["ore.xml"] = R"(<ORE>
  <Setup>
    <Parameter name="asofDate">2026-01-02</Parameter>
    <Parameter name="conventionsFile">conventions.xml</Parameter>
    <Parameter name="marketDataFile">market.txt</Parameter>
  </Setup>
  <Analytics>
    <Analytic type="sensitivity">
      <Parameter name="active">Y</Parameter>
      <Parameter name="sensitivityConfigFile">sensitivity.xml</Parameter>
      <Parameter name="marketConfigFile">simulation.xml</Parameter>
      <Parameter name="recalibrateModels">Y</Parameter>
    </Analytic>
  </Analytics>
</ORE>)";
    pack["conventions.xml"] = "<Conventions/>";
    pack["market.txt"] = "2026-01-02 1.0";

    const auto missing = ores::ore::xml::missing_named_files(pack, roles());

    REQUIRE(missing.size() == 2);
    CHECK(missing[0] == "sensitivity.xml");
    CHECK(missing[1] == "simulation.xml");
}

TEST_CASE("holds_nothing_missing_when_every_named_file_is_present",
          run_package_missing_files_tags) {
    auto lg(ores::logging::make_logger(run_package_missing_files_test_suite));
    std::map<std::string, std::string> pack;
    pack["ore.xml"] = R"(<ORE>
  <Setup>
    <Parameter name="asofDate">2026-01-02</Parameter>
    <Parameter name="nThreads">1</Parameter>
    <Parameter name="conventionsFile">conventions.xml</Parameter>
  </Setup>
  <Analytics>
    <Analytic type="npv"><Parameter name="active">Y</Parameter></Analytic>
  </Analytics>
</ORE>)";
    pack["conventions.xml"] = "<Conventions/>";

    // A flag, a date and a count are not file names.
    CHECK(ores::ore::xml::missing_named_files(pack, roles()).empty());
}

TEST_CASE("drops_the_analytic_whose_files_the_input_does_not_carry",
          run_package_missing_files_tags) {
    auto lg(ores::logging::make_logger(run_package_missing_files_test_suite));
    std::map<std::string, std::string> pack;
    pack["ore.xml"] = R"(<ORE>
  <Setup>
    <Parameter name="asofDate">2026-01-02</Parameter>
    <Parameter name="conventionsFile">conventions.xml</Parameter>
  </Setup>
  <Analytics>
    <Analytic type="npv">
      <Parameter name="active">Y</Parameter>
      <Parameter name="outputFileName">npv.csv</Parameter>
    </Analytic>
    <Analytic type="sensitivity">
      <Parameter name="active">Y</Parameter>
      <Parameter name="marketConfigFile">simulation.xml</Parameter>
      <Parameter name="scenarioOutputFile">scenario.csv</Parameter>
    </Analytic>
  </Analytics>
</ORE>)";
    pack["conventions.xml"] = "<Conventions/>";

    const auto pruned = ores::ore::xml::without_unloadable_analytics(pack, roles());

    // The analytic that cannot load is gone, and the run that could price stays.
    REQUIRE(pruned.dropped.size() == 1);
    CHECK(pruned.dropped[0] == "sensitivity");
    CHECK(ores::ore::xml::missing_named_files(pruned.files, roles()).empty());
    CHECK(pruned.files.at("ore.xml").find("sensitivity") == std::string::npos);
    // A file the analytic writes is not a file it reads, so npv keeps its output
    // name and stays in the document.
    CHECK(pruned.files.at("ore.xml").find("npv") != std::string::npos);
    CHECK(pruned.files.at("ore.xml").find("npv.csv") != std::string::npos);
}

TEST_CASE("hands_back_an_input_whose_analytics_all_load", run_package_missing_files_tags) {
    auto lg(ores::logging::make_logger(run_package_missing_files_test_suite));
    std::map<std::string, std::string> pack;
    pack["ore.xml"] = R"(<ORE>
  <Setup>
    <Parameter name="conventionsFile">conventions.xml</Parameter>
  </Setup>
  <Analytics>
    <Analytic type="npv"><Parameter name="active">Y</Parameter></Analytic>
  </Analytics>
</ORE>)";
    pack["conventions.xml"] = "<Conventions/>";

    const auto pruned = ores::ore::xml::without_unloadable_analytics(pack, roles());

    CHECK(pruned.dropped.empty());
    CHECK(pruned.files.at("ore.xml") == pack.at("ore.xml"));
}

TEST_CASE("reads_a_file_role_from_its_file_type", run_package_missing_files_tags) {
    auto lg(ores::logging::make_logger(run_package_missing_files_test_suite));
    using ores::reporting::domain::file_type;
    const auto type = [](std::optional<std::string> analytic,
                         std::string parameter,
                         std::string direction,
                         std::string kind) {
        file_type t;
        t.analytic_type_code = std::move(analytic);
        t.ore_parameter = std::move(parameter);
        t.direction = std::move(direction);
        t.kind = std::move(kind);
        return t;
    };

    const auto read = ores::ore::xml::file_roles_of(
        {type(std::nullopt, "conventionsFile", "input", "input_document"),
         type("portfolioDetails", "marketObjectFileName", "output", "output_file"),
         type("xva", "cubeFile", "input", "intermediate_file"),
         type("parametricVar", "covarianceInputFile", "input", "data_file")});

    CHECK(read.at({"", "conventionsFile"}) == file_role::input);
    CHECK(read.at({"portfolioDetails", "marketObjectFileName"}) == file_role::output);
    CHECK(read.at({"xva", "cubeFile"}) == file_role::intermediate);
    CHECK(read.at({"parametricVar", "covarianceInputFile"}) == file_role::input);
}

TEST_CASE("keeps_an_analytic_whose_files_it_writes_whatever_their_names",
          run_package_missing_files_tags) {
    auto lg(ores::logging::make_logger(run_package_missing_files_test_suite));
    // portfolioDetails writes both files, and neither parameter's name says so.
    std::map<std::string, std::string> pack;
    pack["ore.xml"] = R"(<ORE>
  <Setup><Parameter name="conventionsFile">conventions.xml</Parameter></Setup>
  <Analytics>
    <Analytic type="portfolioDetails">
      <Parameter name="active">Y</Parameter>
      <Parameter name="marketObjectFileName">marketObjects.csv</Parameter>
      <Parameter name="riskFactorFileName">riskFactors.csv</Parameter>
    </Analytic>
  </Analytics>
</ORE>)";
    pack["conventions.xml"] = "<Conventions/>";

    CHECK(ores::ore::xml::missing_named_files(pack, roles()).empty());
    CHECK(ores::ore::xml::without_unloadable_analytics(pack, roles()).dropped.empty());
}

TEST_CASE("reads_no_file_in_a_parameter_the_file_types_do_not_list",
          run_package_missing_files_tags) {
    auto lg(ores::logging::make_logger(run_package_missing_files_test_suite));
    // A quantile and a version read like file names, and the file types list neither.
    std::map<std::string, std::string> pack;
    pack["ore.xml"] = R"(<ORE>
  <Setup><Parameter name="conventionsFile">conventions.xml</Parameter></Setup>
  <Analytics>
    <Analytic type="parametricVar">
      <Parameter name="active">Y</Parameter>
      <Parameter name="quantiles">0.99</Parameter>
    </Analytic>
    <Analytic type="saccr">
      <Parameter name="active">Y</Parameter>
      <Parameter name="simmVersion">2.1</Parameter>
    </Analytic>
  </Analytics>
</ORE>)";
    pack["conventions.xml"] = "<Conventions/>";

    CHECK(ores::ore::xml::missing_named_files(pack, roles()).empty());
    CHECK(ores::ore::xml::without_unloadable_analytics(pack, roles()).dropped.empty());
}

TEST_CASE("finds_an_intermediate_another_analytic_of_the_run_writes",
          run_package_missing_files_tags) {
    auto lg(ores::logging::make_logger(run_package_missing_files_test_suite));
    std::map<std::string, std::string> pack;
    pack["ore.xml"] = R"(<ORE>
  <Setup><Parameter name="conventionsFile">conventions.xml</Parameter></Setup>
  <Analytics>
    <Analytic type="simulation">
      <Parameter name="active">Y</Parameter>
      <Parameter name="simulationConfigFile">simulation.xml</Parameter>
      <Parameter name="cubeFile">cube.csv.gz</Parameter>
    </Analytic>
    <Analytic type="xva">
      <Parameter name="active">Y</Parameter>
      <Parameter name="cubeFile">cube.csv.gz</Parameter>
    </Analytic>
  </Analytics>
</ORE>)";
    pack["conventions.xml"] = "<Conventions/>";
    pack["simulation.xml"] = "the simulation document";

    CHECK(ores::ore::xml::missing_named_files(pack, roles()).empty());
    CHECK(ores::ore::xml::without_unloadable_analytics(pack, roles()).dropped.empty());
}

TEST_CASE("drops_the_reader_of_an_intermediate_whose_writer_is_dropped",
          run_package_missing_files_tags) {
    auto lg(ores::logging::make_logger(run_package_missing_files_test_suite));
    // The simulation lacks its configuration, so the cube xva reads is never written.
    std::map<std::string, std::string> pack;
    pack["ore.xml"] = R"(<ORE>
  <Setup><Parameter name="conventionsFile">conventions.xml</Parameter></Setup>
  <Analytics>
    <Analytic type="xva">
      <Parameter name="active">Y</Parameter>
      <Parameter name="cubeFile">cube.csv.gz</Parameter>
    </Analytic>
    <Analytic type="simulation">
      <Parameter name="active">Y</Parameter>
      <Parameter name="simulationConfigFile">simulation.xml</Parameter>
      <Parameter name="cubeFile">cube.csv.gz</Parameter>
    </Analytic>
  </Analytics>
</ORE>)";
    pack["conventions.xml"] = "<Conventions/>";

    const auto missing = ores::ore::xml::missing_named_files(pack, roles());
    REQUIRE(missing.size() == 1);
    CHECK(missing[0] == "simulation.xml");

    const auto pruned = ores::ore::xml::without_unloadable_analytics(pack, roles());
    REQUIRE(pruned.dropped.size() == 2);
    CHECK(pruned.dropped[0] == "simulation");
    CHECK(pruned.dropped[1] == "xva");
}

TEST_CASE("owes_no_file_for_a_parameter_left_empty", run_package_missing_files_tags) {
    auto lg(ores::logging::make_logger(run_package_missing_files_test_suite));
    // A parameter the document states with no value names no file, so the check
    // and the prune agree on it.
    std::map<std::string, std::string> pack;
    pack["ore.xml"] = R"(<ORE>
  <Setup><Parameter name="conventionsFile">conventions.xml</Parameter></Setup>
  <Analytics>
    <Analytic type="sensitivity">
      <Parameter name="active">Y</Parameter>
      <Parameter name="sensitivityConfigFile"></Parameter>
      <Parameter name="scenarioOutputFile"></Parameter>
    </Analytic>
  </Analytics>
</ORE>)";
    pack["conventions.xml"] = "<Conventions/>";

    CHECK(ores::ore::xml::missing_named_files(pack, roles()).empty());
    CHECK(ores::ore::xml::without_unloadable_analytics(pack, roles()).dropped.empty());
}
