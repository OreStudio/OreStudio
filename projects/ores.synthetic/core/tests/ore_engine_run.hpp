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
#ifndef ORES_SYNTHETIC_CORE_TESTS_ORE_ENGINE_RUN_HPP
#define ORES_SYNTHETIC_CORE_TESTS_ORE_ENGINE_RUN_HPP

#include "ores.ore.core/results/metric_reader.hpp"
#include "ores.platform/environment/environment.hpp"
#include "ores.platform/filesystem/file.hpp"
#include "ores.testing/project_root.hpp"
#include <boost/asio/io_context.hpp>
#include <boost/process/v2/environment.hpp>
#include <boost/process/v2/process.hpp>
#include <boost/process/v2/start_dir.hpp>
#include <boost/process/v2/stdio.hpp>
#include <algorithm>
#include <catch2/catch_test_macros.hpp>
#include <filesystem>
#include <map>
#include <optional>
#include <regex>
#include <string>
#include <vector>

namespace ores::synthetic::tests {

/// The configuration and market of ORE's Products example.
inline const std::string products_example_input = "external/ore/examples/Products/Input";

/**
 * @brief Copies the Products example's input into a run directory, with the
 * portfolio given, and drops the cashflow and portfolio details analytics so
 * the run prices each trade once.
 */
inline void stage_products_input(const std::filesystem::path& input, const std::string& portfolio) {
    namespace fs = std::filesystem;
    fs::create_directories(input);
    for (const auto& entry :
         fs::directory_iterator(ores::testing::project_root::resolve(products_example_input)))
        fs::copy_file(entry.path(), input / entry.path().filename());

    const auto ore = input / "ore.xml";
    const std::regex reports(
        R"re(<Analytic type="(cashflow|portfolioDetails)">[\s\S]*?</Analytic>)re");
    ores::platform::filesystem::file::write_content(
        ore, std::regex_replace(ores::platform::filesystem::file::read_content(ore), reports, ""));
    ores::platform::filesystem::file::write_content(input / "portfolio.xml", portfolio);
}

/**
 * @brief Runs the ORE engine on Input/ore.xml under the run directory.
 *
 * ORES_ORE_LIBRARY_PATH, when set, goes in front of the library path, for an
 * engine built without an rpath.
 */
inline int run_engine(const std::string& executable, const std::filesystem::path& run_dir) {
    namespace bp2 = boost::process::v2;
    std::vector<bp2::environment::key_value_pair> env;
    const bp2::environment::key library_key("LD_LIBRARY_PATH");
    std::string libraries =
        ores::platform::environment::environment::get_value_or_default("ORES_ORE_LIBRARY_PATH", "");
    for (const auto& entry : bp2::environment::current()) {
        if (!libraries.empty() && entry.key() == library_key) {
            libraries += ":" + entry.value().string();
            continue;
        }
        env.emplace_back(entry);
    }
    if (!libraries.empty())
        env.emplace_back("LD_LIBRARY_PATH=" + libraries);

    boost::asio::io_context context;
    bp2::process engine(context,
                        executable,
                        {"Input/ore.xml"},
                        bp2::process_start_dir(run_dir.string()),
                        bp2::process_environment(env),
                        bp2::process_stdio{.in = nullptr, .out = nullptr, .err = nullptr});
    return engine.wait();
}

/// The value ORE gives one trade; a trade it could not build has none.
struct valuation {
    std::optional<double> npv;
    std::string currency;
};

/// Each trade's value by its id in the run. ORE names a trade it could not build Failed.
inline std::map<std::string, valuation> valuations_of(const std::string& npv_report) {
    const auto read = ores::ore::results::read_metrics_for_file(npv_report, "npv.csv");
    std::string refusals;
    for (const auto& refusal : read.refusals)
        refusals += "\n  " + refusal;
    INFO("refusals:" << refusals);
    REQUIRE(read.refusals.empty());
    std::map<std::string, valuation> out;
    for (const auto& metric : read.metrics) {
        if (metric.measure != "NPV")
            continue;
        const auto type = std::ranges::find_if(
            metric.qualifiers, [](const auto& q) { return q.first == "TradeType"; });
        const bool failed = type != metric.qualifiers.end() && type->second == "Failed";
        out[metric.subject] =
            failed ? valuation{} : valuation{.npv = metric.value, .currency = metric.currency};
    }
    return out;
}

}

#endif
