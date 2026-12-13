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
#include "ores.synthetic.api/feeds/latent_checks.hpp"
#include <algorithm>
#include <catch2/catch_test_macros.hpp>
#include <limits>
#include <string>
#include <vector>

namespace {

using ores::synthetic::feed::distance_check;
using ores::synthetic::feed::inputs_check;
using ores::synthetic::feed::latent_check;
using ores::synthetic::feed::latent_checks_of;
using ores::synthetic::feed::latent_grade;
using ores::synthetic::feed::latent_sample;
using ores::synthetic::feed::latent_shape_fault;
using ores::synthetic::feed::latent_value;
using ores::synthetic::feed::latent_view;
using ores::synthetic::feed::motion_check;
using ores::synthetic::feed::range_check;
using ores::synthetic::feed::shape_check;
using ores::synthetic::feed::views_check;
using ores::synthetic::feed::worst_of;

constexpr const char* latent_checks_tags = "[latent_checks]";

std::vector<std::string> codes_of(const std::vector<latent_check>& checks) {
    std::vector<std::string> codes;
    for (const auto& check : checks)
        codes.push_back(check.code);
    return codes;
}

}

TEST_CASE("an object with every input that states a fresh sample has green inputs",
          latent_checks_tags) {
    const auto check = inputs_check("", {}, 12.0, 120.0);

    CHECK(check.code == "inputs");
    CHECK(check.grade == latent_grade::green);
    CHECK(check.reason.empty());
}

TEST_CASE("an object that produced nothing for the lack of an input is red, with its reason",
          latent_checks_tags) {
    const auto check = inputs_check("curve:EUR", {}, 1.0, 120.0);

    CHECK(check.grade == latent_grade::red);
    CHECK(check.reason == "It produced nothing: curve:EUR");
}

TEST_CASE("an object that left inputs out and still produced is amber, and names them",
          latent_checks_tags) {
    const std::vector<std::string> left{"EUR/TRY: no fixing", "USD/CLP: no curve"};
    const auto check = inputs_check("", left, 1.0, 120.0);

    CHECK(check.grade == latent_grade::amber);
    CHECK(check.reason == "It left out 2: EUR/TRY: no fixing, USD/CLP: no curve");
}

TEST_CASE("an object whose last sample is older than its limit is amber", latent_checks_tags) {
    const auto check = inputs_check("", {}, 300.0, 120.0);

    CHECK(check.grade == latent_grade::amber);
    CHECK(check.reason == "It stated nothing for 300 s; the limit is 120 s");
}

TEST_CASE("a shape with no fault of a kind is green for that kind", latent_checks_tags) {
    const std::vector<latent_shape_fault> faults{{.kind = "butterfly", .where = "1W"}};

    CHECK(shape_check("calendar", faults).grade == latent_grade::green);
    CHECK(shape_check("calendar", faults).code == "calendar");
}

TEST_CASE("an arbitrage is red, and names where it is", latent_checks_tags) {
    const std::vector<latent_shape_fault> faults{{.kind = "butterfly", .where = "1W"},
                                                 {.kind = "calendar", .where = "3M"},
                                                 {.kind = "butterfly", .where = "1M"}};
    const auto check = shape_check("butterfly", faults);

    CHECK(check.grade == latent_grade::red);
    CHECK(check.reason == "Butterfly arbitrage at 1W, 1M");
    CHECK(check.where == std::vector<std::string>{"1W", "1M"});
    CHECK(shape_check("calendar", faults).reason == "Calendar arbitrage at 3M");
}

TEST_CASE("values within their range are green, and so is an object with no value",
          latent_checks_tags) {
    const std::vector<latent_value> values{{.label = "1Y", .value = 0.031},
                                           {.label = "5Y", .value = -0.002}};

    CHECK(range_check(values, -0.05, 0.5).grade == latent_grade::green);
    CHECK(range_check({}, -0.05, 0.5).grade == latent_grade::green);
}

TEST_CASE("a value out of its range, or one that is no number, is red and is named",
          latent_checks_tags) {
    const std::vector<latent_value> values{
        {.label = "1Y", .value = 0.031},
        {.label = "5Y", .value = 0.74},
        {.label = "10Y", .value = std::numeric_limits<double>::quiet_NaN()}};
    const auto check = range_check(values, -0.05, 0.5);

    CHECK(check.grade == latent_grade::red);
    CHECK(check.reason.find("5Y = 0.74") != std::string::npos);
    CHECK(check.reason.find("10Y") != std::string::npos);
    CHECK(check.reason.find("1Y = 0.031") == std::string::npos);
    CHECK(check.where == std::vector<std::string>{"5Y", "10Y"});
}

TEST_CASE("an object that moved over its samples is green", latent_checks_tags) {
    const std::vector<double> levels{1.16, 1.16, 1.161, 1.16, 1.16};

    CHECK(motion_check(levels).grade == latent_grade::green);
}

TEST_CASE("an object whose every sample states one level is amber", latent_checks_tags) {
    const std::vector<double> levels{1.16, 1.16, 1.16, 1.16, 1.16};
    const auto check = motion_check(levels);

    CHECK(check.grade == latent_grade::amber);
    CHECK(check.reason == "It did not move over its last 5 samples");
}

TEST_CASE("too few samples cannot show that an object stood still", latent_checks_tags) {
    const std::vector<double> levels{1.16, 1.16, 1.16};

    CHECK(motion_check(levels).grade == latent_grade::green);
}

TEST_CASE("views that deliver are green", latent_checks_tags) {
    const std::vector<latent_view> views{{.name = "bloomberg",
                                          .expected = 5,
                                          .delivered = 5,
                                          .stale = 1,
                                          .distance = 0.002,
                                          .allowed = 0.01},
                                         {.name = "lseg",
                                          .expected = 5,
                                          .delivered = 4,
                                          .stale = 0,
                                          .distance = 0.004,
                                          .allowed = 0.004}};

    CHECK(views_check(views).grade == latent_grade::green);
    CHECK(distance_check(views).grade == latent_grade::green);
}

TEST_CASE("a view that stated no point is red, and a view that only repeats is amber",
          latent_checks_tags) {
    const std::vector<latent_view> silent{
        {.name = "bloomberg", .expected = 5, .delivered = 5, .stale = 5},
        {.name = "lseg", .expected = 5, .delivered = 0}};
    const std::vector<latent_view> repeating{
        {.name = "bloomberg", .expected = 5, .delivered = 5, .stale = 5}};

    CHECK(views_check(silent).grade == latent_grade::red);
    CHECK(views_check(silent).reason == "No point from lseg");
    CHECK(views_check(silent).where == std::vector<std::string>{"lseg"});
    CHECK(views_check(repeating).grade == latent_grade::amber);
    CHECK(views_check(repeating).reason == "Every point repeats from bloomberg");
}

TEST_CASE("a view farther from the clean values than its profile allows is amber",
          latent_checks_tags) {
    const std::vector<latent_view> views{
        {.name = "bloomberg", .expected = 5, .delivered = 5, .distance = 0.07, .allowed = 0.08},
        {.name = "lseg", .expected = 5, .delivered = 5, .distance = 0.081, .allowed = 0.05}};
    const auto check = distance_check(views);

    CHECK(check.grade == latent_grade::amber);
    CHECK(check.reason == "Farther from the clean values than its profile allows: "
                          "lseg at 0.0810, allowed 0.0500");
    CHECK(check.where == std::vector<std::string>{"lseg"});
}

TEST_CASE("an object is stale after five of its mean intervals, and no sooner than two minutes",
          latent_checks_tags) {
    using ores::synthetic::feed::latent_stale_after_seconds;

    CHECK(latent_stale_after_seconds(3600.0) == 120.0);
    CHECK(latent_stale_after_seconds(60.0) == 300.0);
    CHECK(latent_stale_after_seconds(0.0) == 120.0);
}

TEST_CASE("each kind states the checks that apply to it", latent_checks_tags) {
    const std::vector<double> levels{1.0};
    const latent_sample spot{.object = "s", .kind = "fx_spot", .low = 0.0, .high = 10.0};
    const latent_sample surface{.object = "v", .kind = "fx_vol_surface", .low = 0.0, .high = 5.0};
    const latent_sample derived{.object = "d", .kind = "derived_fx_vol"};
    const latent_sample swaption{
        .object = "w", .kind = "swaption_vol_surface", .low = 0.0, .high = 0.1};

    // A swaption tenor's expiries are options on different swaps, so no calendar check applies.
    CHECK(codes_of(latent_checks_of(swaption, levels, 0.0)) ==
          std::vector<std::string>{
              "inputs", "range", "motion", "butterfly", "views", "view_distance"});
    // Each caplet is an option on a forward rate of its own, so no calendar check applies.
    const latent_sample cap{
        .object = "c", .kind = "cap_floor_vol_surface", .low = 0.0, .high = 0.1};
    CHECK(codes_of(latent_checks_of(cap, levels, 0.0)) ==
          std::vector<std::string>{
              "inputs", "range", "motion", "butterfly", "views", "view_distance"});
    CHECK(codes_of(latent_checks_of(spot, levels, 0.0)) ==
          std::vector<std::string>{"inputs", "range", "motion"});
    CHECK(codes_of(latent_checks_of(surface, levels, 0.0)) ==
          std::vector<std::string>{
              "inputs", "range", "motion", "calendar", "butterfly", "views", "view_distance"});
    CHECK(codes_of(latent_checks_of(derived, levels, 0.0)) ==
          std::vector<std::string>{"inputs", "range"});
}

TEST_CASE("the health of an object is the worst grade among its checks", latent_checks_tags) {
    latent_sample surface{.object = "v", .kind = "fx_vol_surface", .low = 0.001, .high = 5.0};
    surface.values = {{.label = "1M ATM", .value = 0.09}};
    surface.views = {{.name = "lseg", .expected = 5, .delivered = 5, .stale = 5}};
    const std::vector<double> levels{0.09};

    CHECK(worst_of(latent_checks_of(surface, levels, 0.0)) == latent_grade::amber);
    surface.shape_faults = {{.kind = "calendar", .where = "3M"}};
    CHECK(worst_of(latent_checks_of(surface, levels, 0.0)) == latent_grade::red);
    CHECK(worst_of({}) == latent_grade::green);
}
