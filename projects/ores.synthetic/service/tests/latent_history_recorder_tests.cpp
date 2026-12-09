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
#include "../src/latent_history_recorder.hpp"
#include <catch2/catch_test_macros.hpp>
#include <chrono>
#include <string>
#include <vector>

namespace {

using ores::synthetic::messaging::latent_object;
using ores::synthetic::service::latent_history_rows;

constexpr const char* history_recorder_tags = "[latent_history_recorder]";

latent_object sampled(std::string name, std::string health) {
    latent_object object;
    object.name = std::move(name);
    object.kind = "fx_vol_surface";
    object.health = std::move(health);
    object.observed_at = std::chrono::system_clock::time_point{std::chrono::hours{490000}};
    object.values = {{.label = "1M 25P", .value = 0.081}, {.label = "1M ATM", .value = 0.075}};
    object.checks = {{.code = "bounds", .grade = "green", .reason = "Within \"bounds\"."}};
    return object;
}

}

TEST_CASE("the history keeps every sampled object with the fields the insert reads",
          history_recorder_tags) {
    const std::vector<latent_object> objects{sampled("audusd", "amber")};

    const auto rows = latent_history_rows(objects);

    CHECK(rows.front() == '[');
    CHECK(rows.back() == ']');
    for (const auto* key : {"\"name\":\"audusd\"",
                            "\"kind\":\"fx_vol_surface\"",
                            "\"health\":\"amber\"",
                            "\"observed_at\":\"2025-",
                            "\"values\":[",
                            "\"label\":\"1M 25P\"",
                            "\"checks\":["}) {
        INFO(key);
        CHECK(rows.find(key) != std::string::npos);
    }
    CHECK(rows.find("Within \\\"bounds\\\".") != std::string::npos);
}

TEST_CASE("an object the generator holds no sample of leaves no row", history_recorder_tags) {
    const std::vector<latent_object> objects{
        sampled("eurusd", "green"), sampled("waiting", "none"), sampled("usdjpy", "red")};

    const auto rows = latent_history_rows(objects);

    CHECK(rows.find("\"name\":\"eurusd\"") != std::string::npos);
    CHECK(rows.find("\"name\":\"usdjpy\"") != std::string::npos);
    CHECK(rows.find("\"name\":\"waiting\"") == std::string::npos);
    CHECK(rows.find("},{") != std::string::npos);
}

TEST_CASE("a market with nothing sampled writes an empty array", history_recorder_tags) {
    const std::vector<latent_object> objects{sampled("waiting", "none")};

    CHECK(latent_history_rows(objects) == "[]");
}
