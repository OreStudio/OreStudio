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
#include "../src/latent_history_handler.hpp"
#include <catch2/catch_test_macros.hpp>
#include <chrono>
#include <optional>
#include <string>
#include <vector>

namespace {

using ores::synthetic::service::latent_history_kept;
using ores::synthetic::service::latent_history_picks;
using ores::synthetic::service::latent_history_rows_t;
using ores::synthetic::service::latent_history_samples;
using ores::synthetic::service::settings_changes;
using namespace std::chrono_literals;

constexpr const char* history_handler_tags = "[latent_history_handler]";

std::vector<std::optional<std::string>>
history_row(std::string at, std::optional<std::string> label, std::optional<std::string> value) {
    return {
        std::move(at), "2026-12-09T15:00:00.000000Z", "green", std::move(label), std::move(value)};
}

}

TEST_CASE("the rows of one instant are one sample, in the order the object stated them",
          history_handler_tags) {
    const latent_history_rows_t rows{
        history_row("2026-12-09T15:00:47.000000Z", "1W 25P", "0.124"),
        history_row("2026-12-09T15:00:47.000000Z", "1W ATM", "0.116"),
        history_row("2026-12-09T15:01:47.000000Z", "1W 25P", "0.125"),
        history_row("2026-12-09T15:01:47.000000Z", "1W ATM", "0.117"),
    };

    const auto samples = latent_history_samples(rows);

    REQUIRE(samples.size() == 2);
    CHECK(samples[0].health == "green");
    REQUIRE(samples[0].values.size() == 2);
    CHECK(samples[0].values[0].label == "1W 25P");
    CHECK(samples[0].values[1].value == 0.116);
    CHECK(samples[1].values[1].value == 0.117);
    CHECK(samples[1].sampled_at - samples[0].sampled_at == 60s);
}

TEST_CASE("a sample that states no value is kept, with no values", history_handler_tags) {
    const latent_history_rows_t rows{
        history_row("2026-12-09T15:00:47.000000Z", std::nullopt, std::nullopt),
        history_row("2026-12-09T15:01:47.000000Z", "spot", "1.16"),
    };

    const auto samples = latent_history_samples(rows);

    REQUIRE(samples.size() == 2);
    CHECK(samples[0].values.empty());
    CHECK(samples[1].values.size() == 1);
}

TEST_CASE("the rows one save writes a moment apart are one change of settings",
          history_handler_tags) {
    const std::chrono::system_clock::time_point saved{std::chrono::hours{490000}};

    const auto changes =
        settings_changes({saved + 400ms, saved, saved + 90ms, saved + 7min, saved + 7min + 30ms});

    REQUIRE(changes.size() == 2);
    CHECK(changes[0] == saved);
    CHECK(changes[1] == saved + 7min);
}

TEST_CASE("a slow save whose rows run past a minute is still one change", history_handler_tags) {
    const std::chrono::system_clock::time_point saved{std::chrono::hours{490000}};

    const auto changes = settings_changes({saved, saved + 40s, saved + 80s, saved + 120s});

    REQUIRE(changes.size() == 1);
    CHECK(changes[0] == saved);
}

TEST_CASE("a comparison reads the oldest, the latest and the last sample before each change",
          history_handler_tags) {
    const std::chrono::system_clock::time_point t0{std::chrono::hours{490000}};
    std::vector<latent_history_kept> kept;
    for (int i = 0; i < 10; ++i)
        kept.push_back({"m" + std::to_string(i), t0 + std::chrono::minutes{i} + 40s});

    const auto picks = latent_history_picks(kept, {t0 + 3min + 50s, t0 + 6min + 10s});

    CHECK(picks == std::vector<std::string>{"m0", "m3", "m5", "m9"});
}

TEST_CASE("a change before every sample and a change twice in one minute pick nothing more",
          history_handler_tags) {
    const std::chrono::system_clock::time_point t0{std::chrono::hours{490000}};
    const std::vector<latent_history_kept> kept{{"m0", t0 + 40s}, {"m1", t0 + 100s}};

    CHECK(latent_history_picks(kept, {t0, t0 + 50s, t0 + 55s}) ==
          std::vector<std::string>{"m0", "m1"});
    CHECK(latent_history_picks({}, {t0}).empty());
}
