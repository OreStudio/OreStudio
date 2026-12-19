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
#include "ores.ore.core/xml/compute_device.hpp"
#include <catch2/catch_test_macros.hpp>
#include <string>

namespace {

const std::string compute_device_tags("[ore][compute_device]");

std::string engines(const std::string& parameters) {
    return "<PricingEngines><Product type=\"ScriptedTrade\"><EngineParameters>" + parameters +
           "</EngineParameters></Product></PricingEngines>";
}

const std::string opted_in =
    R"(<Parameter name="UseExternalComputeDevice_FxTaRF">true</Parameter>)";
const std::string on_cpu =
    R"(<Parameter name="ExternalComputeDevice">BasicCpu/Default/Default</Parameter>)";

}

TEST_CASE("a_gpu_run_names_the_device_and_the_precision_once", compute_device_tags) {
    const ores::ore::xml::input_files files{{"pricingengine.xml", engines(opted_in + on_cpu)}};

    const auto out = ores::ore::xml::with_compute_device(files, "OpenCL/A/B", true);

    CHECK(
        out.at("pricingengine.xml") ==
        engines(opted_in + R"(<Parameter name="ExternalComputeDevice">OpenCL/A/B</Parameter>)" +
                R"(<Parameter name="UseDoublePrecisionForExternalCalculation">true</Parameter>)"));
}

TEST_CASE("the_device_of_the_run_replaces_the_one_the_configuration_states", compute_device_tags) {
    const ores::ore::xml::input_files files{{"pricingengine.xml", engines(opted_in + on_cpu)}};
    const auto gpu = ores::ore::xml::with_compute_device(files, "OpenCL/A/B", true);

    const auto back = ores::ore::xml::with_compute_device(gpu, ores::ore::xml::cpu_device, false);

    CHECK(back == ores::ore::xml::with_compute_device(files, ores::ore::xml::cpu_device, false));
}

TEST_CASE("a_file_that_names_no_device_is_unchanged", compute_device_tags) {
    const ores::ore::xml::input_files files{{"pricingengine.xml", engines("")},
                                            {"ore.xml", "<ORE/>"}};

    CHECK(ores::ore::xml::with_compute_device(files, "OpenCL/A/B", true) == files);
}

TEST_CASE("a_node_puts_its_own_device_in_the_place_kept_for_it", compute_device_tags) {
    const ores::ore::xml::input_files files{{"pricingengine.xml", engines(on_cpu)}};
    const auto packaged =
        ores::ore::xml::with_compute_device(files, ores::ore::xml::node_device, false);

    const auto document =
        ores::ore::xml::with_node_device(packaged.at("pricingengine.xml"), "OpenCL/A/B");

    CHECK(document ==
          ores::ore::xml::with_compute_device(files, "OpenCL/A/B", false).at("pricingengine.xml"));
}
