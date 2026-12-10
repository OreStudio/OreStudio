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
#include "ores.analytics.quant/math/rng_stream.hpp"
#include "ores.synthetic.api/domain/yield_curve_process_parameter_mapping.hpp"
#include <boost/uuid/random_generator.hpp>
#include <algorithm>
#include <catch2/catch_approx.hpp>
#include <catch2/catch_test_macros.hpp>
#include <cstddef>
#include <map>
#include <stdexcept>
#include <string>
#include <vector>

using ores::analytics::quant::math::rng_stream;
using ores::analytics::quant::math::stream_key;
using ores::synthetic::domain::ir_curve_generation_config_process_parameter_value;
using ores::synthetic::domain::map_parameters_to_yield_curve_process;
using ores::synthetic::domain::yield_curve_process_parameter_definition;

namespace {

struct parameter_rows {
    std::vector<yield_curve_process_parameter_definition> definitions;
    std::vector<ir_curve_generation_config_process_parameter_value> values;
};

parameter_rows rows_of(const std::string& type, const std::map<std::string, double>& named) {
    parameter_rows out;
    for (const auto& [name, value] : named) {
        yield_curve_process_parameter_definition d;
        d.process_type_code = type;
        d.parameter_name = name;
        d.id = boost::uuids::random_generator()();
        out.definitions.push_back(d);
        ir_curve_generation_config_process_parameter_value v;
        v.parameter_definition_id = d.id;
        v.parameter_value = value;
        out.values.push_back(v);
    }
    return out;
}

auto build(const std::string& type, const std::map<std::string, double>& named) {
    const auto rows = rows_of(type, named);
    return map_parameters_to_yield_curve_process(
        type, rows.definitions, rows.values, rng_stream(stream_key{}), 1.0 / 252.0);
}

}

TEST_CASE("a square-root curve with a shift starts below zero and stays above minus its shift",
          "[yield_curve_process_parameter_mapping]") {
    const auto process = build("COX_INGERSOLL_ROSS",
                               {{"kappa", 0.01},
                                {"theta", 0.04},
                                {"sigma", 0.05},
                                {"initial_rate", -0.005},
                                {"shift", 0.0082}});
    CHECK(process->current() == Catch::Approx(-0.005));
    double lowest = process->current();
    for (int i = 0; i < 252 * 10; ++i)
        lowest = std::min(lowest, process->next());
    CHECK(lowest >= -0.0082);
}

TEST_CASE("a square-root curve with no shift is the plain process",
          "[yield_curve_process_parameter_mapping]") {
    const auto plain =
        build("COX_INGERSOLL_ROSS",
              {{"kappa", 0.2}, {"theta", 0.04}, {"sigma", 0.05}, {"initial_rate", 0.03}});
    const auto zero = build(
        "COX_INGERSOLL_ROSS",
        {{"kappa", 0.2}, {"theta", 0.04}, {"sigma", 0.05}, {"initial_rate", 0.03}, {"shift", 0.0}});
    for (std::size_t years = 1; years <= 30; years += 7)
        CHECK(plain->discount_factor(years) == Catch::Approx(zero->discount_factor(years)));
    CHECK_THROWS_AS(
        build("COX_INGERSOLL_ROSS",
              {{"kappa", 0.2}, {"theta", 0.04}, {"sigma", 0.05}, {"initial_rate", -0.005}}),
        std::invalid_argument);
}

TEST_CASE("a shift is refused on a process that does not read one",
          "[yield_curve_process_parameter_mapping]") {
    CHECK_THROWS_AS(build("VASICEK",
                          {{"kappa", 0.2},
                           {"theta", 0.04},
                           {"sigma", 0.01},
                           {"initial_rate", 0.03},
                           {"shift", 0.01}}),
                    std::invalid_argument);
}

TEST_CASE("a curve that states its variance factor carries it, and publishes the same curve",
          "[yield_curve_process_parameter_mapping]") {
    const std::map<std::string, double> rate{
        {"kappa", 0.2}, {"theta", 0.04}, {"sigma", 0.01}, {"initial_rate", 0.03}};
    auto with_factor = rate;
    with_factor.insert({{"variance_reversion", 1.0},
                        {"volatility_of_variance", 0.6},
                        {"variance_correlation", -0.3}});
    for (const std::string type : {"HULL_WHITE", "VASICEK", "COX_INGERSOLL_ROSS"}) {
        INFO(type);
        const auto plain = build(type, rate);
        const auto factored = build(type, with_factor);
        CHECK(plain->physical_volatility()->factor_count == 1);
        const auto state = factored->physical_volatility().value();
        CHECK(state.factor_count == 2);
        CHECK(state.factors[1].reversion == 1.0);
        CHECK(state.factors[1].volatility_of_variance == 0.6);
        CHECK(state.factors[1].correlation == -0.3);
        for (int i = 0; i < 252; ++i)
            REQUIRE(factored->next() == plain->next());
        CHECK(factored->discount_factor(2520) == plain->discount_factor(2520));
    }
}

TEST_CASE("a curve that states part of its variance factor is refused",
          "[yield_curve_process_parameter_mapping]") {
    CHECK_THROWS_AS(build("HULL_WHITE",
                          {{"kappa", 0.2},
                           {"theta", 0.04},
                           {"sigma", 0.01},
                           {"initial_rate", 0.03},
                           {"variance_reversion", 1.0},
                           {"volatility_of_variance", 0.6}}),
                    std::invalid_argument);
}
