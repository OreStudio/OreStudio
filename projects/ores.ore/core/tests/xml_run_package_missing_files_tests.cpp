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
    CHECK(missing[0].analytic == "sensitivity");
    CHECK(missing[0].file == "sensitivity.xml");
    CHECK(missing[1].analytic == "sensitivity");
    CHECK(missing[1].file == "simulation.xml");
    CHECK(ores::ore::xml::describe_missing(missing) ==
          "the analytic 'sensitivity' reads sensitivity.xml and simulation.xml");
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

TEST_CASE("names_each_analytic_and_the_setup_with_the_files_it_lacks",
          run_package_missing_files_tags) {
    auto lg(ores::logging::make_logger(run_package_missing_files_test_suite));
    std::map<std::string, std::string> pack;
    pack["ore.xml"] = R"(<ORE>
  <Setup>
    <Parameter name="conventionsFile">conventions.xml</Parameter>
    <Parameter name="marketDataFile">market.txt</Parameter>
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

    const auto missing = ores::ore::xml::missing_named_files(pack, roles());

    // npv writes its file and owes nothing; the Setup and sensitivity each lack one.
    REQUIRE(missing.size() == 2);
    CHECK(ores::ore::xml::describe_missing(missing) ==
          "the Setup block reads market.txt; the analytic 'sensitivity' reads simulation.xml");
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
}

TEST_CASE("owes_an_intermediate_only_its_writer_inputs_need", run_package_missing_files_tags) {
    auto lg(ores::logging::make_logger(run_package_missing_files_test_suite));
    // The simulation lacks its configuration; xva reads the cube the simulation writes.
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
    // The cube's writer is in the document, so the run lacks only what the writer reads.
    REQUIRE(missing.size() == 1);
    CHECK(missing[0].analytic == "simulation");
    CHECK(missing[0].file == "simulation.xml");
}

TEST_CASE("owes_no_file_for_a_parameter_left_empty", run_package_missing_files_tags) {
    auto lg(ores::logging::make_logger(run_package_missing_files_test_suite));
    // A parameter the document states with no value names no file.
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
}

namespace {

ores::reporting::domain::file_type file_type_of(const std::string& analytic,
                                                const std::string& parameter,
                                                const std::string& configuration_type) {
    ores::reporting::domain::file_type t;
    if (!analytic.empty())
        t.analytic_type_code = analytic;
    t.ore_parameter = parameter;
    t.configuration_type_code = configuration_type;
    return t;
}

ores::reporting::messaging::run_analytic
run_analytic_of(const std::string& type,
                const std::string& active,
                std::vector<ores::reporting::messaging::run_parameter> parameters) {
    ores::reporting::messaging::run_analytic a;
    a.analytic.analytic_type_code = type;
    a.analytic.active = active;
    a.parameters = std::move(parameters);
    return a;
}

std::vector<ores::reporting::domain::file_type> configuration_file_types() {
    return {file_type_of("", "conventionsFile", "conventions"),
            file_type_of("sensitivity", "sensitivityConfigFile", "sensitivity"),
            file_type_of("sensitivity", "marketConfigFile", "simulation"),
            file_type_of("simulation", "simulationConfigFile", "simulation")};
}

}

TEST_CASE("names_every_file_the_run_document_gives_a_configuration",
          run_package_missing_files_tags) {
    auto lg(ores::logging::make_logger(run_package_missing_files_test_suite));
    ores::reporting::messaging::run_document document;
    document.files = {{.parameter = "conventionsFile", .name = "conventions.xml"}};
    document.analytics = {
        run_analytic_of("sensitivity",
                        "Y",
                        {{.name = "sensitivityConfigFile", .value = "sensitivity.xml"},
                         {.name = "marketConfigFile", .value = "simulation.xml"}}),
        run_analytic_of("simulation",
                        "Y",
                        {{.name = "simulationConfigFile", .value = "simulation.xml"},
                         {.name = "simulationMarketFile", .value = "simulationmarket.xml"}})};
    const auto types = configuration_file_types();

    using ores::ore::xml::files_a_configuration_fills;
    CHECK(files_a_configuration_fills(document, types, "conventions") ==
          std::vector<std::string>{"conventions.xml"});
    CHECK(files_a_configuration_fills(document, types, "sensitivity") ==
          std::vector<std::string>{"sensitivity.xml"});
    // Two analytics name the simulation document by one name, so it is written once;
    // a parameter the file types give no configuration type names nothing.
    CHECK(files_a_configuration_fills(document, types, "simulation") ==
          std::vector<std::string>{"simulation.xml"});
    CHECK(files_a_configuration_fills(document, types, "netting_set_definitions").empty());
}

TEST_CASE("names_a_file_once_when_the_setup_and_an_analytic_both_name_it",
          run_package_missing_files_tags) {
    auto lg(ores::logging::make_logger(run_package_missing_files_test_suite));
    ores::reporting::messaging::run_document document;
    document.files = {{.parameter = "simulationFile", .name = "simulation.xml"}};
    document.analytics = {run_analytic_of(
        "sensitivity", "Y", {{.name = "marketConfigFile", .value = "simulation.xml"}})};
    auto types = configuration_file_types();
    types.push_back(file_type_of("", "simulationFile", "simulation"));

    CHECK(ores::ore::xml::files_a_configuration_fills(document, types, "simulation") ==
          std::vector<std::string>{"simulation.xml"});
}

TEST_CASE("names_no_file_for_an_analytic_that_is_off", run_package_missing_files_tags) {
    auto lg(ores::logging::make_logger(run_package_missing_files_test_suite));
    ores::reporting::messaging::run_document document;
    document.analytics = {run_analytic_of(
        "sensitivity", "N", {{.name = "sensitivityConfigFile", .value = "sensitivity.xml"}})};
    CHECK(ores::ore::xml::files_a_configuration_fills(
              document, configuration_file_types(), "sensitivity")
              .empty());
}

TEST_CASE("owes_no_file_for_an_analytic_that_is_off", run_package_missing_files_tags) {
    auto lg(ores::logging::make_logger(run_package_missing_files_test_suite));
    std::map<std::string, std::string> pack;
    pack["ore.xml"] = R"(<ORE>
  <Setup><Parameter name="conventionsFile">conventions.xml</Parameter></Setup>
  <Analytics>
    <Analytic type="sensitivity">
      <Parameter name="active">N</Parameter>
      <Parameter name="sensitivityConfigFile">sensitivity.xml</Parameter>
      <Parameter name="marketConfigFile">simulation.xml</Parameter>
    </Analytic>
  </Analytics>
</ORE>)";
    pack["conventions.xml"] = "<Conventions/>";

    CHECK(ores::ore::xml::missing_named_files(pack, roles()).empty());
}
