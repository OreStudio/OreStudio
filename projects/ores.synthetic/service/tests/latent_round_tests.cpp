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
 * this program; if not, write to the Free Software Foundation, Inc., 51
 * Franklin Street, Fifth Floor, Boston, MA 02110-1301, USA.
 *
 */
#include "../src/latent_round.hpp"
#include "../src/latent_series_writer.hpp"
#include <catch2/catch_test_macros.hpp>
#include <chrono>
#include <string>
#include <vector>

namespace {

using ores::synthetic::feed::latent_grade;
using ores::synthetic::service::latent_known;
using ores::synthetic::service::latent_object_id;
using ores::synthetic::service::latent_pg_array;
using ores::synthetic::service::latent_reading;
using ores::synthetic::service::latent_round_of;

constexpr const char* round_tags = "[latent_round]";

const std::chrono::system_clock::time_point sampled_at{std::chrono::hours{490000}};
const std::chrono::system_clock::time_point graded_at = sampled_at + std::chrono::seconds{4};

latent_reading surface(std::vector<std::string> labels) {
    latent_reading reading;
    reading.sample.object = "synthetic.latent.fx.fx_vol_surface.audusd";
    reading.sample.kind = "fx_vol_surface";
    reading.sample.at = sampled_at;
    double value = 0.07;
    for (auto& label : labels)
        reading.sample.values.push_back({.label = std::move(label), .value = value += 0.001});
    reading.sample.views = {{.name = "vendor_a",
                             .expected = 10,
                             .delivered = 9,
                             .stale = 2,
                             .distance = 0.004,
                             .allowed = 0.003}};
    reading.checks = {{.code = "inputs", .grade = latent_grade::green},
                      {.code = "butterfly",
                       .grade = latent_grade::red,
                       .reason = "An arbitrage.",
                       .where = {"1M", "3M", "1M"}}};
    return reading;
}

}

TEST_CASE("an object's identifier is derived from its name alone", round_tags) {
    CHECK(latent_object_id("audusd") == latent_object_id("audusd"));
    CHECK(latent_object_id("audusd") != latent_object_id("eurusd"));
}

TEST_CASE("a round states every value, grade, failing cell and view of a reading", round_tags) {
    latent_known known;
    const std::vector readings{surface({"1M ATM", "1M 25P"})};

    const auto round = latent_round_of(readings, graded_at, known);

    const auto id = latent_object_id("synthetic.latent.fx.fx_vol_surface.audusd");
    REQUIRE(round.names.size() == 1);
    CHECK(round.names[0].object_id == id);
    CHECK(round.names[0].kind == "fx_vol_surface");

    REQUIRE(round.coords.size() == 2);
    CHECK(round.coords[0].coord == 1);
    CHECK(round.coords[0].label == "1M ATM");
    CHECK(round.coords[1].coord == 2);
    CHECK(round.coords[1].label == "1M 25P");

    REQUIRE(round.values.size() == 2);
    CHECK(round.values[1].coord == 2);
    CHECK(round.values[1].ts == sampled_at);

    REQUIRE(round.grades.size() == 2);
    CHECK(round.grades[1].check_code == "butterfly");
    CHECK(round.grades[1].grade == 2);
    CHECK(round.grades[1].ts == graded_at);
    CHECK(round.grades[0].grade == 0);

    REQUIRE(round.faults.size() == 2);
    CHECK(round.faults[0].cell == "1M");
    CHECK(round.faults[1].cell == "3M");
    CHECK(round.faults[0].ts == graded_at);

    REQUIRE(round.views.size() == 1);
    CHECK(round.views[0].repeated == 2);
    CHECK(round.views[0].ts == sampled_at);
}

TEST_CASE("a later round keeps each label's coordinate and numbers only a new label", round_tags) {
    latent_known known;
    const std::vector first{surface({"1M ATM", "1M 25P"})};
    (void)latent_round_of(first, graded_at, known);

    const std::vector second{surface({"1M 25P", "2M ATM", "1M ATM"})};
    const auto round = latent_round_of(second, graded_at + std::chrono::seconds{10}, known);

    CHECK(round.names.empty());
    REQUIRE(round.coords.size() == 1);
    CHECK(round.coords[0].label == "2M ATM");
    CHECK(round.coords[0].coord == 3);
    REQUIRE(round.values.size() == 3);
    CHECK(round.values[0].coord == 2);
    CHECK(round.values[1].coord == 3);
    CHECK(round.values[2].coord == 1);
}

TEST_CASE("an object that produced nothing is graded and states no value", round_tags) {
    latent_known known;
    auto reading = surface({});
    reading.sample.refusal = "No spot.";
    reading.sample.views.clear();
    reading.checks = {{.code = "inputs", .grade = latent_grade::red, .reason = "No spot."}};
    const std::vector readings{reading};

    const auto round = latent_round_of(readings, graded_at, known);

    CHECK(round.values.empty());
    CHECK(round.coords.empty());
    REQUIRE(round.grades.size() == 1);
    CHECK(round.grades[0].reason == "No spot.");
}

TEST_CASE("an array literal quotes each element and escapes its quotes", round_tags) {
    CHECK(latent_pg_array({}) == "{}");
    CHECK(latent_pg_array({"1M ATM", "a \"b\"", "c\\d"}) == R"({"1M ATM","a \"b\"","c\\d"})");
}

TEST_CASE("a round on forgotten knowledge states the names and coordinates again", round_tags) {
    latent_known known;
    const std::vector readings{surface({"1M ATM", "1M 25P"})};
    (void)latent_round_of(readings, graded_at, known);

    known = {};
    const auto round = latent_round_of(readings, graded_at + std::chrono::seconds{10}, known);

    CHECK(round.names.size() == 1);
    REQUIRE(round.coords.size() == 2);
    CHECK(round.coords[0].coord == 1);
    CHECK(round.coords[1].coord == 2);
}

TEST_CASE("a time column keeps the microsecond of each instant", round_tags) {
    using ores::synthetic::service::latent_column;
    using ores::synthetic::service::latent_value_row;
    const std::vector<latent_value_row> rows{
        {.coord = 1, .ts = sampled_at + std::chrono::microseconds{123}, .value = 0.5},
        {.coord = 1, .ts = sampled_at + std::chrono::microseconds{124}, .value = 0.6}};

    const auto column = latent_column(rows, [](auto& r) { return r.ts; });

    CHECK(column.find(".000123Z") != std::string::npos);
    CHECK(column.find(".000124Z") != std::string::npos);
}

TEST_CASE("a round keeps the law's numbers with the values of a reading", round_tags) {
    latent_known known;
    auto reading = surface({"1M ATM"});
    reading.sample.law_values = {{.label = "law skew 1M", .value = -0.12}};
    const std::vector readings{reading};

    const auto round = latent_round_of(readings, graded_at, known);

    REQUIRE(round.coords.size() == 2);
    CHECK(round.coords[1].label == "law skew 1M");
    REQUIRE(round.values.size() == 2);
    CHECK(round.values[1].coord == 2);
    CHECK(round.values[1].value == -0.12);
}
