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
#include "ores.ore.core/domain/run_document_projection.hpp"
#include "ores.ore.core/xml/ibor_fallbacks.hpp"
#include <catch2/catch_test_macros.hpp>
#include <optional>
#include <string>

namespace {

const std::string ibor_fallbacks_test_suite("ores::ore::core::tests");
const std::string ibor_fallbacks_tags("[ore][ibor_fallbacks]");

const std::string run_document = R"(<ORE>
  <Setup>
    <Parameter name="asofDate">2026-12-09</Parameter>
    <Parameter name="marketConfigFile">todaysmarket.xml</Parameter>
  </Setup>
  <Analytics>
    <Analytic type="npv"><Parameter name="active">Y</Parameter></Analytic>
  </Analytics>
</ORE>)";

}

TEST_CASE("a_run_disables_the_ibor_fallbacks_when_it_names_none", ibor_fallbacks_tags) {
    auto lg(ores::logging::make_logger(ibor_fallbacks_test_suite));
    using ores::ore::domain::run_document_projection;
    ores::ore::xml::input_files files{{"ore.xml", run_document}};

    const auto out = ores::ore::xml::with_ibor_fallbacks_disabled(files);

    CHECK(run_document_projection::setup_file(out.at("ore.xml"), "iborFallbackConfig") ==
          std::optional<std::string>{"iborfallbackconfig.xml"});
    CHECK(run_document_projection::as_of_date(out.at("ore.xml")) ==
          std::optional<std::string>{"2026-12-09"});
    const auto& config = out.at("iborfallbackconfig.xml");
    CHECK(config.find("<EnableIborFallbacks>false</EnableIborFallbacks>") != std::string::npos);
    CHECK(config.find("<UseRfrCurveInTodaysMarket>false</UseRfrCurveInTodaysMarket>") !=
          std::string::npos);
    CHECK(config.find("<UseRfrCurveInSimulationMarket>false</UseRfrCurveInSimulationMarket>") !=
          std::string::npos);
    CHECK(config.find("<Fallbacks/>") != std::string::npos);
}

TEST_CASE("a_run_that_names_its_own_fallbacks_keeps_them", ibor_fallbacks_tags) {
    auto lg(ores::logging::make_logger(ibor_fallbacks_test_suite));
    using ores::ore::domain::run_document_projection;
    ores::ore::xml::input_files files{
        {"ore.xml",
         run_document_projection::with_setup_file(run_document, "iborFallbackConfig", "own.xml")},
        {"own.xml", "<IborFallbackConfig/>"}};

    CHECK(ores::ore::xml::with_ibor_fallbacks_disabled(files) == files);
}

TEST_CASE("files_without_a_run_document_are_left_alone", ibor_fallbacks_tags) {
    auto lg(ores::logging::make_logger(ibor_fallbacks_test_suite));
    ores::ore::xml::input_files files{{"todaysmarket.xml", "<TodaysMarket/>"}};
    CHECK(ores::ore::xml::with_ibor_fallbacks_disabled(files) == files);
}
