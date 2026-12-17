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
#include "../src/latent_market_handler.hpp"
#include "../src/latent_monitor.hpp"
#include <algorithm>
#include <catch2/catch_test_macros.hpp>
#include <chrono>
#include <set>
#include <string>
#include <vector>

namespace {

using ores::synthetic::feed::latent_sample;
using ores::synthetic::service::latent_monitor;
using ores::synthetic::service::latent_objects_of;
using namespace std::chrono_literals;

constexpr const char* latent_monitor_tags = "[latent_monitor]";

const std::chrono::system_clock::time_point latent_start{std::chrono::hours{1000}};

latent_sample spot_sample(double value, std::chrono::seconds after, std::string name = "eurusd") {
    return {.object = std::move(name),
            .kind = "fx_spot",
            .at = latent_start + after,
            .values = {{.label = "spot", .value = value}},
            .low = 1.0e-9,
            .high = 1.0e7};
}

}

TEST_CASE("a sample of an object is due once an interval", latent_monitor_tags) {
    latent_monitor monitor(10s);

    CHECK(monitor.due("eurusd", latent_start));
    monitor.observe(spot_sample(1.16, 0s));
    CHECK_FALSE(monitor.due("eurusd", latent_start + 9s));
    CHECK(monitor.due("eurusd", latent_start + 10s));
    CHECK(monitor.due("gbpusd", latent_start + 1s));
}

TEST_CASE("the monitor answers the last sample of each object with its checks",
          latent_monitor_tags) {
    latent_monitor monitor;
    monitor.observe(spot_sample(1.16, 0s));
    monitor.observe(spot_sample(1.17, 10s));
    monitor.observe(spot_sample(0.79, 5s, "gbpusd"));

    const auto readings = monitor.readings(latent_start + 12s);
    REQUIRE(readings.size() == 2);
    CHECK(readings[0].sample.object == "eurusd");
    CHECK(readings[0].sample.values.front().value == 1.17);
    CHECK(readings[0].checks.size() == 3);
    CHECK(readings[1].sample.object == "gbpusd");
}

TEST_CASE("an object that stops stating samples reads as stale", latent_monitor_tags) {
    latent_monitor monitor;
    monitor.observe(spot_sample(1.16, 0s));

    const auto readings = monitor.readings(latent_start + 300s);
    REQUIRE(readings.size() == 1);
    const auto inputs =
        std::ranges::find(readings[0].checks, "inputs", &ores::synthetic::feed::latent_check::code);
    REQUIRE(inputs != readings[0].checks.end());
    CHECK(inputs->grade == ores::synthetic::feed::latent_grade::amber);
}

TEST_CASE("an object that did not move over its samples states it", latent_monitor_tags) {
    latent_monitor monitor;
    for (int i = 0; i < 5; ++i)
        monitor.observe(spot_sample(1.16, std::chrono::seconds{10 * i}));

    const auto readings = monitor.readings(latent_start + 41s);
    const auto motion =
        std::ranges::find(readings[0].checks, "motion", &ores::synthetic::feed::latent_check::code);
    REQUIRE(motion != readings[0].checks.end());
    CHECK(motion->grade == ores::synthetic::feed::latent_grade::amber);
}

TEST_CASE("an object silent for an hour is forgotten", latent_monitor_tags) {
    latent_monitor monitor;
    monitor.observe(spot_sample(-1.0, 0s));
    monitor.observe(spot_sample(1.16, 10s));
    monitor.observe(spot_sample(1.17, 3700s));
    monitor.observe(spot_sample(0.79, 0s, "gbpusd"));

    const auto readings = monitor.readings(latent_start + 3701s);
    REQUIRE(readings.size() == 1);
    CHECK(readings[0].sample.object == "eurusd");
}

TEST_CASE("an object that still runs is not forgotten, however long it states nothing",
          latent_monitor_tags) {
    latent_monitor monitor;
    monitor.observe(spot_sample(1.16, 0s));
    monitor.observe(spot_sample(0.79, 0s, "gbpusd"));

    const auto readings = monitor.readings(latent_start + 2h, {"eurusd"});
    REQUIRE(readings.size() == 1);
    CHECK(readings[0].sample.object == "eurusd");
    const auto inputs =
        std::ranges::find(readings[0].checks, "inputs", &ores::synthetic::feed::latent_check::code);
    REQUIRE(inputs != readings[0].checks.end());
    CHECK(inputs->grade == ores::synthetic::feed::latent_grade::amber);
}

TEST_CASE("a move of any value of an object is a move of the object", latent_monitor_tags) {
    latent_monitor monitor;
    for (int i = 0; i < 5; ++i)
        monitor.observe({.object = "curve",
                         .kind = "ir_curve",
                         .at = latent_start + std::chrono::seconds{10 * i},
                         .values = {{.label = "1M", .value = 0.03},
                                    {.label = "10Y", .value = 0.04 + 0.0001 * i}},
                         .low = -0.05,
                         .high = 0.5});

    const auto readings = monitor.readings(latent_start + 41s);
    const auto motion =
        std::ranges::find(readings[0].checks, "motion", &ores::synthetic::feed::latent_check::code);
    REQUIRE(motion != readings[0].checks.end());
    CHECK(motion->grade == ores::synthetic::feed::latent_grade::green);
}

TEST_CASE("an object with a longer limit of silence is kept for twice that limit",
          latent_monitor_tags) {
    latent_monitor monitor;
    monitor.observe({.object = "derived",
                     .kind = "derived_fx_vol",
                     .at = latent_start,
                     .stale_after_seconds = 7200.0});

    CHECK(monitor.readings(latent_start + 4h - 1s).size() == 1);
    CHECK(monitor.readings(latent_start + 4h + 1s).empty());
}

TEST_CASE("the wire states each object from its record, and what is live from the watch",
          latent_monitor_tags) {
    using ores::synthetic::feed::latent_grade;
    using ores::synthetic::service::latent_record;
    latent_monitor monitor;
    monitor.observe(spot_sample(1.16, 0s));
    monitor.observe({.object = "derived",
                     .kind = "derived_fx_vol",
                     .at = latent_start,
                     .left_out = {"EUR/TRY: no fixing"},
                     .stale_after_seconds = 7200.0});
    const auto now = latent_start + 5s;
    const auto readings = monitor.readings(now);
    const std::vector<latent_record> records{
        {.name = "derived",
         .kind = "derived_fx_vol",
         .graded_at = now,
         .checks = {{.code = "inputs", .grade = latent_grade::amber, .reason = "EUR/TRY"}}},
        {.name = "eurusd",
         .kind = "fx_spot",
         .graded_at = now,
         .checks = {{.code = "inputs"}, {.code = "range"}},
         .observed_at = latent_start,
         .values = {{.label = "spot", .value = 1.16}}},
        {.name = "gbpusd",
         .kind = "fx_spot",
         .graded_at = now,
         .checks = {{.code = "inputs"},
                    {.code = "range", .grade = latent_grade::red, .where = {"spot"}}},
         .changes = {{.at = latent_start,
                      .check = {.code = "range", .grade = latent_grade::red},
                      .from = latent_grade::green}},
         .observed_at = latent_start,
         .values = {{.label = "spot", .value = -1.0}}}};

    const auto objects = latent_objects_of(records, readings, {"eurusd"}, "", now);
    REQUIRE(objects.size() == 3);
    CHECK(objects[0].name == "derived");
    CHECK(objects[0].state == "running");
    CHECK(objects[0].health == "amber");
    CHECK(objects[1].name == "eurusd");
    CHECK(objects[1].kind == "fx_spot");
    CHECK(objects[1].state == "running");
    CHECK(objects[1].health == "green");
    CHECK(objects[1].observed_at == latent_start);
    CHECK(objects[1].watched_since == latent_start);
    REQUIRE(objects[1].values.size() == 1);
    CHECK(objects[1].values.front().value == 1.16);
    CHECK(objects[2].name == "gbpusd");
    CHECK(objects[2].state == "stopped");
    CHECK(objects[2].health == "red");
    CHECK(objects[2].watched_since == now);
    REQUIRE(objects[2].changes.size() == 1);
    CHECK(objects[2].changes.front().code == "range");
    CHECK(objects[2].changes.front().from == "green");
    CHECK(objects[2].changes.front().grade == "red");
    REQUIRE(objects[2].checks.size() == 2);
    CHECK(objects[2].checks[1].where == std::vector<std::string>{"spot"});

    const auto spots = latent_objects_of(records, readings, {"eurusd"}, "fx_spot", now);
    CHECK(spots.size() == 2);
}

TEST_CASE("an object whose inputs are red states no values", latent_monitor_tags) {
    using ores::synthetic::feed::latent_grade;
    using ores::synthetic::service::latent_record;
    const auto now = latent_start + 5s;
    const std::vector<latent_record> records{
        {.name = "eurusd",
         .kind = "fx_spot",
         .graded_at = now,
         .checks = {{.code = "inputs", .grade = latent_grade::red, .reason = "No fixing."}},
         .observed_at = latent_start,
         .values = {{.label = "spot", .value = 1.16}}}};

    const auto objects = latent_objects_of(records, {}, {"eurusd"}, "", now);
    REQUIRE(objects.size() == 1);
    CHECK(objects[0].health == "red");
    CHECK(objects[0].values.empty());
}

TEST_CASE("an object the watch grades and the record lacks is a gap of the record",
          latent_monitor_tags) {
    latent_monitor monitor;
    monitor.observe(spot_sample(1.16, 0s));
    const auto now = latent_start + 5s;
    const auto readings = monitor.readings(now);

    const auto objects = latent_objects_of({}, readings, {"eurusd"}, "", now);
    REQUIRE(objects.size() == 1);
    CHECK(objects[0].state == "running");
    CHECK(objects[0].health == "none");
    CHECK(objects[0].reason.find("record of the last minute holds none") != std::string::npos);
    CHECK(objects[0].checks.empty());
}

TEST_CASE("a node of the graph that holds no sample is an object that says why",
          latent_monitor_tags) {
    using ores::synthetic::service::latent_node;
    latent_monitor monitor;
    monitor.observe(spot_sample(1.16, 0s));
    const auto now = latent_start + 5s;
    const auto readings = monitor.readings(now);
    const std::vector<latent_node> nodes{
        {.name = "eurusd", .kind = "fx_spot", .state = "running", .expected = true},
        {.name = "audusd.surface",
         .kind = "fx_vol_surface",
         .state = "stopped",
         .reason = "Stopped by an operator."},
        {.name = "chfusd.surface",
         .kind = "fx_vol_surface",
         .state = "starved",
         .reason = "usdchf is stopped."},
        {.name = "gbpusd", .kind = "fx_spot", .state = "running", .expected = true},
        {.name = "nzdusd", .kind = "fx_spot", .state = "running", .expected = true},
        {.name = "unused", .kind = "fx_spot", .state = "running"},
    };

    const std::vector<ores::synthetic::service::latent_record> records{
        {.name = "eurusd", .kind = "fx_spot", .graded_at = now, .checks = {{.code = "inputs"}}}};
    const auto objects = latent_objects_of(records, readings, {"eurusd", "gbpusd"}, "", now, nodes);
    REQUIRE(objects.size() == 5);
    CHECK(objects[0].name == "audusd.surface");
    CHECK(objects[0].state == "stopped");
    CHECK(objects[0].health == "none");
    CHECK(objects[0].reason == "Stopped by an operator.");
    CHECK(objects[0].checks.empty());
    CHECK(objects[1].name == "chfusd.surface");
    CHECK(objects[1].state == "starved");
    CHECK(objects[1].reason == "usdchf is stopped.");
    CHECK(objects[2].name == "eurusd");
    CHECK(objects[2].health == "green");
    CHECK(objects[2].reason.empty());
    CHECK(objects[3].name == "gbpusd");
    CHECK(objects[3].state == "running");
    CHECK(objects[3].health == "none");
    CHECK(objects[3].reason.find("no sample yet") != std::string::npos);
    CHECK(objects[4].name == "nzdusd");
    CHECK(objects[4].state == "stopped");
    CHECK(objects[4].reason.find("does not run it") != std::string::npos);

    const auto surfaces =
        latent_objects_of(records, readings, {"eurusd", "gbpusd"}, "fx_vol_surface", now, nodes);
    CHECK(surfaces.size() == 2);
}

TEST_CASE("the wire states a trace's paths and its turn, with the grades named",
          latent_monitor_tags) {
    using ores::synthetic::feed::latent_grade;
    using ores::synthetic::service::latent_trace;
    using ores::synthetic::service::latent_trace_response_of;
    const auto now = std::chrono::system_clock::now();
    const latent_trace trace{
        .paths = {{.label = "1M ATM",
                   .points = {{.at = now - 60s, .value = 0.1}, {.at = now, .value = 0.2}}}},
        .turn =
            ores::synthetic::service::latent_turn{.last_good_at = now - 60s,
                                                  .first_bad_at = now,
                                                  .last_good = {{.label = "1M ATM", .value = 0.1}},
                                                  .first_bad = {{.label = "1M ATM", .value = 0.2}},
                                                  .failed = {{.code = "range",
                                                              .grade = latent_grade::red,
                                                              .reason = "Out of range.",
                                                              .where = {"1M ATM"}}}}};

    const auto resp = latent_trace_response_of(trace);

    REQUIRE(resp.paths.size() == 1);
    REQUIRE(resp.paths[0].points.size() == 2);
    CHECK(resp.paths[0].points[1].value == 0.2);
    REQUIRE(resp.turn.has_value());
    CHECK(resp.turn->first_bad_at == now);
    CHECK(resp.turn->first_bad[0].value == 0.2);
    REQUIRE(resp.turn->failed.size() == 1);
    CHECK(resp.turn->failed[0].grade == "red");
    CHECK(resp.turn->failed[0].where == std::vector<std::string>{"1M ATM"});

    CHECK(!latent_trace_response_of(latent_trace{}).turn.has_value());
}

TEST_CASE("a surface states its law from the watch, and its law's numbers only in its trace",
          latent_monitor_tags) {
    using ores::synthetic::service::latent_record;
    latent_monitor monitor;
    ores::synthetic::messaging::latent_law law;
    law.underlying = "eurusd";
    law.expiries.push_back({});
    law.expiries.back().expiry_id = "1M";
    monitor.observe({.object = "surface",
                     .kind = "fx_vol_surface",
                     .at = latent_start,
                     .law = law,
                     .law_values = {{.label = "law skew 1M", .value = -0.12}}});
    const auto now = latent_start + 5s;
    const auto readings = monitor.readings(now);
    const std::vector<latent_record> records{
        {.name = "surface",
         .kind = "fx_vol_surface",
         .graded_at = now,
         .checks = {{.code = "inputs"}},
         .observed_at = latent_start,
         .values = {{.label = "1M ATM", .value = 0.08}, {.label = "law skew 1M", .value = -0.12}}}};

    const auto objects = latent_objects_of(records, readings, {"surface"}, "", now);
    REQUIRE(objects.size() == 1);
    REQUIRE(objects[0].values.size() == 1);
    CHECK(objects[0].values.front().label == "1M ATM");
    REQUIRE(objects[0].law);
    CHECK(objects[0].law->underlying == "eurusd");
    REQUIRE(objects[0].law->expiries.size() == 1);
    CHECK(objects[0].law->expiries.front().expiry_id == "1M");
}
