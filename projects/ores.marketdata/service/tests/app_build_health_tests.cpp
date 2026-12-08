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
 * this program; if not, write to the Free Software Foundation, Inc., 51 Franklin
 * Street, Fifth Floor, Boston, MA 02110-1301, USA.
 */
#include "ores.marketdata.service/app/build_health.hpp"
#include <algorithm>
#include <chrono>
#include <catch2/catch_test_macros.hpp>
#include <string>
#include <vector>

constexpr const char* build_health_tags = "[build_health]";

namespace {

using ores::marketdata::messaging::fx_vol_missing_pillar;
using ores::marketdata::messaging::fx_vol_pillar_fit;
using ores::marketdata::messaging::fx_vol_violation;
using ores::marketdata::service::app::build_health;
using ores::marketdata::service::app::build_measure;
using ores::marketdata::service::app::fx_vol_surface_health;
using ores::marketdata::service::app::health_grade;
using ores::marketdata::service::app::ir_vol_surface_health;
using ores::marketdata::service::app::to_string;

constexpr double fx_tolerance = 0.001;
constexpr double ir_tolerance = 0.0001;

std::vector<fx_vol_pillar_fit> fx_pillars(double error_at_first = 0.0002) {
    return {{.point = "1W_ATM",
             .expiry = "1W",
             .label = "ATM",
             .error = error_at_first,
             .beyond_tolerance = error_at_first > fx_tolerance},
            {.point = "1M_ATM", .expiry = "1M", .label = "ATM", .error = 0.0001},
            {.point = "1M_25C", .expiry = "1M", .label = "25C", .error = 0.0003}};
}

std::vector<ores::marketdata::messaging::ir_vol_cell_fit>
ir_cells(double error_at_first = 0.00002) {
    return {{.expiry = "1Y",
             .term = "5Y",
             .max_error = error_at_first,
             .beyond_tolerance = error_at_first > ir_tolerance,
             .quotes = 5},
            {.expiry = "1Y", .term = "10Y", .max_error = 0.00001, .quotes = 5}};
}

const build_measure& measure_named(const build_health& health, const std::string& code) {
    const auto found = std::ranges::find_if(
        health.measures, [&code](const build_measure& m) { return m.code == code; });
    REQUIRE(found != health.measures.end());
    return *found;
}

}

TEST_CASE("a grade is stated as green, amber or red", build_health_tags) {
    CHECK(to_string(health_grade::green) == "green");
    CHECK(to_string(health_grade::amber) == "amber");
    CHECK(to_string(health_grade::red) == "red");
}

TEST_CASE("an fx surface that fits, converges and is free of arbitrage is green",
          build_health_tags) {
    const auto pillars = fx_pillars();
    const auto health = fx_vol_surface_health(true, 0.0003, fx_tolerance, pillars, {}, {});

    CHECK(health.grade == health_grade::green);
    for (const auto& measure : health.measures) {
        CHECK(measure.grade == health_grade::green);
        CHECK(measure.where.empty());
    }
    CHECK(measure_named(health, "pillars_within_tolerance").value == 3.0);
    CHECK(measure_named(health, "pillars_quoted").limit == 3.0);
}

TEST_CASE("a butterfly arbitrage makes an fx surface red and names its expiry", build_health_tags) {
    const auto pillars = fx_pillars();
    const std::vector<fx_vol_violation> violations{
        {.kind = "butterfly", .expiry = "1W", .description = "negative density"}};
    const auto health = fx_vol_surface_health(true, 0.0003, fx_tolerance, pillars, violations, {});

    CHECK(health.grade == health_grade::red);
    const auto& butterfly = measure_named(health, "butterfly_arbitrage");
    CHECK(butterfly.grade == health_grade::red);
    CHECK(butterfly.value == 1.0);
    CHECK(butterfly.where == std::vector<std::string>{"1W"});
    CHECK(measure_named(health, "calendar_arbitrage").grade == health_grade::green);
}

TEST_CASE("a pillar beyond the tolerance makes an fx surface amber and names the pillar",
          build_health_tags) {
    const auto pillars = fx_pillars(0.004);
    const auto health = fx_vol_surface_health(true, 0.004, fx_tolerance, pillars, {}, {});

    CHECK(health.grade == health_grade::amber);
    CHECK(measure_named(health, "fit_error_worst").grade == health_grade::amber);
    const auto& within = measure_named(health, "pillars_within_tolerance");
    CHECK(within.grade == health_grade::amber);
    CHECK(within.value == 2.0);
    CHECK(within.limit == 3.0);
    CHECK(within.where == std::vector<std::string>{"1W_ATM"});
}

TEST_CASE("a pillar no contributor quoted makes an fx surface amber", build_health_tags) {
    const auto pillars = fx_pillars();
    const std::vector<fx_vol_missing_pillar> missing{{.point = "2Y_10P", .series_ids = {}}};
    const auto health = fx_vol_surface_health(true, 0.0003, fx_tolerance, pillars, {}, missing);

    CHECK(health.grade == health_grade::amber);
    const auto& quoted = measure_named(health, "pillars_quoted");
    CHECK(quoted.value == 3.0);
    CHECK(quoted.limit == 4.0);
    CHECK(quoted.where == std::vector<std::string>{"2Y_10P"});
}

TEST_CASE("a search that did not converge makes an fx surface amber", build_health_tags) {
    const auto pillars = fx_pillars();
    const auto health = fx_vol_surface_health(false, 0.0003, fx_tolerance, pillars, {}, {});

    CHECK(health.grade == health_grade::amber);
    CHECK(measure_named(health, "search_converged").grade == health_grade::amber);
}

TEST_CASE("a violation of a kind the unit does not name still makes an fx surface red",
          build_health_tags) {
    const auto pillars = fx_pillars();
    const std::vector<fx_vol_violation> violations{
        {.kind = "vertical", .expiry = "3M", .description = "a kind added later"}};
    const auto health = fx_vol_surface_health(true, 0.0003, fx_tolerance, pillars, violations, {});

    CHECK(health.grade == health_grade::red);
    const auto& other = measure_named(health, "other_arbitrage");
    CHECK(other.grade == health_grade::red);
    CHECK(other.where == std::vector<std::string>{"vertical 3M"});
    CHECK(measure_named(health, "butterfly_arbitrage").grade == health_grade::green);
}

TEST_CASE("a worst error beyond the tolerance with no pillar flagged is amber and names no pillar",
          build_health_tags) {
    const auto pillars = fx_pillars();
    const auto health = fx_vol_surface_health(true, 0.004, fx_tolerance, pillars, {}, {});

    CHECK(health.grade == health_grade::amber);
    const auto& worst = measure_named(health, "fit_error_worst");
    CHECK(worst.grade == health_grade::amber);
    CHECK(worst.where.empty());
    CHECK(measure_named(health, "pillars_within_tolerance").grade == health_grade::green);
}

TEST_CASE("the health of a surface is its worst measure", build_health_tags) {
    const auto pillars = fx_pillars(0.004);
    const std::vector<fx_vol_violation> violations{
        {.kind = "calendar", .expiry = "1M", .description = "variance falls"}};
    const auto health = fx_vol_surface_health(true, 0.004, fx_tolerance, pillars, violations, {});

    CHECK(health.grade == health_grade::red);
    CHECK(measure_named(health, "fit_error_worst").grade == health_grade::amber);
    CHECK(measure_named(health, "calendar_arbitrage").grade == health_grade::red);
}

TEST_CASE("an interest rate surface that fits every cell is green", build_health_tags) {
    const auto cells = ir_cells();
    const auto health = ir_vol_surface_health(0.00002, ir_tolerance, cells, {}, {});

    CHECK(health.grade == health_grade::green);
    CHECK(measure_named(health, "cells_within_tolerance").value == 2.0);
}

TEST_CASE("a cell beyond the tolerance makes an interest rate surface amber and names the cell",
          build_health_tags) {
    const auto cells = ir_cells(0.0005);
    const auto health = ir_vol_surface_health(0.0005, ir_tolerance, cells, {}, {});

    CHECK(health.grade == health_grade::amber);
    CHECK(measure_named(health, "cells_within_tolerance").where ==
          std::vector<std::string>{"1Y x 5Y"});
}

TEST_CASE("a cell that lacks a strike level makes an interest rate surface amber",
          build_health_tags) {
    const auto cells = ir_cells();
    const std::vector<ores::marketdata::messaging::ir_vol_missing_cell> missing{
        {.expiry = "10Y", .term = "30Y", .missing_levels = {"+100"}}};
    const auto health = ir_vol_surface_health(0.00002, ir_tolerance, cells, {}, missing);

    CHECK(health.grade == health_grade::amber);
    const auto& incomplete = measure_named(health, "cells_incomplete");
    CHECK(incomplete.value == 1.0);
    CHECK(incomplete.where == std::vector<std::string>{"10Y x 30Y"});
}

TEST_CASE("a violation makes an interest rate surface red", build_health_tags) {
    const auto cells = ir_cells();
    const std::vector<ores::marketdata::messaging::ir_vol_violation> violations{
        {.kind = "butterfly",
         .expiry = "1Y",
         .term = "5Y",
         .strike_level = "-100",
         .description = "negative density"}};
    const auto health = ir_vol_surface_health(0.00002, ir_tolerance, cells, violations, {});

    CHECK(health.grade == health_grade::red);
    CHECK(measure_named(health, "arbitrage").where == std::vector<std::string>{"1Y x 5Y"});
}

namespace {

using ores::marketdata::service::app::spot_health;
using ores::marketdata::service::app::spot_tick;

const std::chrono::system_clock::time_point spot_now{std::chrono::hours{1000}};

/**
 * The newest observations of a spot, the newest first and a second apart. The
 * values are given the newest first.
 */
std::vector<spot_tick> spot_ticks(const std::vector<double>& values,
                                  std::chrono::seconds age_of_newest = std::chrono::seconds{2}) {
    std::vector<spot_tick> ticks;
    auto at = spot_now - age_of_newest;
    for (const auto value : values) {
        ticks.push_back({.at = at, .value = value});
        at -= std::chrono::seconds{1};
    }
    return ticks;
}

}

TEST_CASE("a spot that is fresh, moves and stays near its median is green", build_health_tags) {
    const auto ticks = spot_ticks({1.1602, 1.1601, 1.1603, 1.1600, 1.1604, 1.1602});
    const auto health = spot_health(ticks, spot_now);

    CHECK(health.grade == health_grade::green);
    CHECK(measure_named(health, "spot_age_hours").grade == health_grade::green);
    CHECK(measure_named(health, "spot_moves").value == 5.0);
    CHECK(measure_named(health, "spot_jump_worst").grade == health_grade::green);
}

TEST_CASE("a spot with no observation is red, and states no other measure", build_health_tags) {
    const auto health = spot_health({}, spot_now);

    CHECK(health.grade == health_grade::red);
    REQUIRE(health.measures.size() == 1);
    CHECK(health.measures.front().code == "spot_observed");
}

TEST_CASE("a spot whose latest value is not a positive number is red", build_health_tags) {
    const auto ticks = spot_ticks({0.0, 1.1601, 1.1603});
    const auto health = spot_health(ticks, spot_now);

    CHECK(health.grade == health_grade::red);
    CHECK(measure_named(health, "spot_positive").grade == health_grade::red);
}

TEST_CASE("a spot whose latest observation is old is amber", build_health_tags) {
    const auto ticks = spot_ticks({1.1602, 1.1601, 1.1603}, std::chrono::hours{96});
    const auto health = spot_health(ticks, spot_now);

    CHECK(health.grade == health_grade::amber);
    const auto& age = measure_named(health, "spot_age_hours");
    CHECK(age.grade == health_grade::amber);
    CHECK(age.value == 96.0);
    CHECK(age.limit == 72.0);
}

TEST_CASE("a spot whose newest observations state one value is amber", build_health_tags) {
    const auto ticks = spot_ticks({1.16, 1.16, 1.16, 1.16, 1.16, 1.17});
    const auto health = spot_health(ticks, spot_now, {.motion_window = 5});

    CHECK(health.grade == health_grade::amber);
    CHECK(measure_named(health, "spot_moves").value == 0.0);
    CHECK(measure_named(health, "spot_moves").grade == health_grade::amber);
}

TEST_CASE("a spot with too few observations to show it stood still states no motion",
          build_health_tags) {
    const auto ticks = spot_ticks({1.16, 1.16, 1.16});
    const auto health = spot_health(ticks, spot_now);

    CHECK(health.grade == health_grade::green);
    CHECK(std::ranges::none_of(health.measures,
                               [](const build_measure& m) { return m.code == "spot_moves"; }));
}

TEST_CASE("a recent observation far from the median of a spot is amber", build_health_tags) {
    const auto ticks = spot_ticks({1.1602, 1.2500, 1.1603, 1.1600, 1.1604, 1.1602, 1.1601, 1.1603});
    const auto health = spot_health(ticks, spot_now);

    CHECK(health.grade == health_grade::amber);
    const auto& jump = measure_named(health, "spot_jump_worst");
    CHECK(jump.grade == health_grade::amber);
    CHECK(jump.value > 0.07);
}

TEST_CASE("an old observation far from the median of a spot is no jump", build_health_tags) {
    const auto ticks = spot_ticks({1.1602, 1.1601, 1.1603, 1.1600, 1.1604, 1.1602, 1.2500, 1.1603});
    const auto health = spot_health(ticks, spot_now);

    CHECK(measure_named(health, "spot_jump_worst").grade == health_grade::green);
}

TEST_CASE("a spot observed two days ago, as after a weekend, is not old", build_health_tags) {
    const auto ticks = spot_ticks({1.1602, 1.1601, 1.1603}, std::chrono::hours{50});

    CHECK(measure_named(spot_health(ticks, spot_now), "spot_age_hours").grade ==
          health_grade::green);
}

TEST_CASE("a spot that trends within the limit across its observations is no jump",
          build_health_tags) {
    std::vector<double> values;
    for (int i = 0; i < 60; ++i)
        values.push_back(1.20 - 0.0005 * i);
    const auto health = spot_health(spot_ticks(values), spot_now);

    const auto& jump = measure_named(health, "spot_jump_worst");
    CHECK(jump.grade == health_grade::green);
    CHECK(jump.value > 0.01);
}
