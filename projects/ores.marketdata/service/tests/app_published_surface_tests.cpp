/* -*- mode: c++; tab-width: 4; c-indent-level: 4; c-basic-offset: 4; indent-tabs-mode: nil -*-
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
#include "ores.marketdata.service/app/derived_market_object_kind.hpp"
#include "ores.marketdata.service/app/fx_vol_surface_publication_kind.hpp"
#include "ores.marketdata.service/app/publication_lifecycle.hpp"
#include "ores.marketdata.service/app/staleness_policy.hpp"
#include "ores.testing/uuid_of.hpp"
#include "published_surface_fixture.hpp"
#include <algorithm>
#include <catch2/catch_test_macros.hpp>
#include <chrono>
#include <cstdint>
#include <stdexcept>
#include <string>
#include <vector>

constexpr const char* published_surface_tags = "[published_surface][database]";

namespace {

using ores::marketdata::service::app::staleness_policy;
using ores::marketdata::service::tests::surface_fixture;

/// The instant a fixture is published at when the test wants it to read as fresh.
std::chrono::system_clock::time_point a_minute_ago() {
    return std::chrono::system_clock::now() - std::chrono::minutes{1};
}

/// Puts the threshold back, so a suite that changes it leaves no verdict behind.
struct threshold_guard final {
    std::int64_t was = staleness_policy::threshold_seconds();
    ~threshold_guard() {
        staleness_policy::configure(was);
    }
};

}

TEST_CASE("a_set_that_names_a_surface_twice_is_refused_in_words", published_surface_tags) {
    const auto published_at =
        std::chrono::system_clock::time_point{std::chrono::sys_days{std::chrono::year_month_day{
            std::chrono::year{2026}, std::chrono::month{11}, std::chrono::day{9}}}};
    const surface_fixture f(published_at);
    REQUIRE(f.party.has_value());
    // The store would refuse the repeat at the natural key, in words a caller
    // cannot read, so the set is refused before anything is written.
    try {
        // The raise is discarded on purpose: this set must throw.
        (void)ores::marketdata::service::app::raise_publication(
            *f.party,
            ores::marketdata::service::app::derived_kind::fx_vol_surface,
            {{.subject_key = f.blueprint_id(), .as_of = published_at},
             {.subject_key = f.blueprint_id(), .as_of = published_at}},
            "A set that repeats itself",
            *f.party->party_id());
        FAIL("A set that names one surface twice was raised.");
    } catch (const std::invalid_argument& e) {
        const auto message = std::string(e.what());
        CHECK(message.find("twice") != std::string::npos);
        CHECK(message.find(f.blueprint_id()) != std::string::npos);
    }
}

TEST_CASE("the_published_surface_states_its_model_its_convention_and_its_grid",
          published_surface_tags) {
    // The age this case reads is a minute, so the threshold it is judged by must be
    // this case's own and not whatever a case before it configured.
    threshold_guard guard;
    staleness_policy::configure(3600);
    surface_fixture f(a_minute_ago());

    const auto resp = f.read();

    INFO("message: " << resp.message);
    REQUIRE(resp.success);
    // A strike column called ATM is not a volatility without the model it was
    // fitted by and the delta convention it is quoted under.
    CHECK(resp.model == "ssvi");
    CHECK(resp.delta_type == "Spot");
    CHECK(resp.strike_convention == "delta");
    CHECK(resp.publish_request_id == f.request_id());
    CHECK(resp.published_by.empty() == false);
    CHECK(resp.stale == false);

    CHECK(resp.grid.expiries == std::vector<std::string>{"1W", "1M"});
    CHECK(resp.grid.strikes ==
          std::vector<std::string>{"DEL/Spot/Put/25", "ATM", "DEL/Spot/Call/25"});
    REQUIRE(resp.grid.points.size() == 6);
    CHECK(resp.grid.points.front().expiry == "1W");
    CHECK(resp.grid.points.front().strike == "DEL/Spot/Put/25");
    CHECK(resp.grid.points.front().volatility == 0.095);
}

TEST_CASE("a_convention_that_does_not_resolve_states_absolute_strikes", published_surface_tags) {
    surface_fixture f(a_minute_ago(), false);

    const auto resp = f.read();

    INFO("message: " << resp.message);
    REQUIRE(resp.success);
    CHECK(resp.model == "ssvi");
    CHECK(resp.delta_type.empty());
    // The blueprint names a convention by a soft reference and this one does not
    // resolve, so its strikes are levels and the read must not invent a delta type.
    CHECK(resp.strike_convention == "absolute");
    CHECK(resp.grid.strikes == std::vector<std::string>{"1.05", "1.10", "1.15"});
}

TEST_CASE("the_stale_verdict_is_the_server_threshold_and_not_the_age_alone",
          published_surface_tags) {
    threshold_guard guard;
    surface_fixture f(std::chrono::system_clock::now() - std::chrono::hours{2});

    staleness_policy::configure(3600);
    const auto fresh_by_an_hour = f.read();
    REQUIRE(fresh_by_an_hour.success);
    CHECK(fresh_by_an_hour.stale == true);

    staleness_policy::configure(3 * 24 * 3600);
    const auto fresh_by_three_days = f.read();
    REQUIRE(fresh_by_three_days.success);
    CHECK(fresh_by_three_days.stale == false);
}

TEST_CASE("an_as_of_before_the_publication_finds_no_surface_and_says_so", published_surface_tags) {
    surface_fixture f(a_minute_ago());

    const auto resp = f.read(f.published_at() - std::chrono::seconds{1});

    CHECK(resp.success == false);
    CHECK(resp.message.empty() == false);
    CHECK(resp.grid.points.empty());
}

TEST_CASE("a_slice_for_one_expiry_holds_the_numbers_that_row_of_the_grid_holds",
          published_surface_tags) {
    surface_fixture f(a_minute_ago());
    const auto grid = f.read();
    REQUIRE(grid.success);

    ores::marketdata::messaging::get_published_fx_vol_surface_request q;
    q.blueprint_id = f.blueprint_id();
    q.as_of = f.published_at();
    q.expiry = "1W";
    const auto slice =
        ores::marketdata::service::app::fx_vol_surface_published_reader::read_published(*f.party,
                                                                                        q);

    INFO("message: " << slice.message);
    REQUIRE(slice.success);
    // The slice is a fact about the same surface, not a second read of it: one expiry,
    // every strike, and the same numbers the grid states for them.
    CHECK(slice.grid.expiries == std::vector<std::string>{"1W"});
    // The answer names the series it read, so a caller can ask for the same surface again.
    CHECK(slice.series_id == grid.series_id);
    CHECK(slice.series_id.empty() == false);
    CHECK(slice.grid.strikes == grid.grid.strikes);
    REQUIRE(slice.grid.points.size() == 3);
    for (std::size_t i = 0; i < slice.grid.points.size(); ++i) {
        CHECK(slice.grid.points[i].expiry == "1W");
        CHECK(slice.grid.points[i].strike == grid.grid.strikes[i]);
        CHECK(slice.grid.points[i].volatility == grid.grid.points[i].volatility);
    }
}

TEST_CASE("a_slice_for_one_strike_holds_the_numbers_that_column_holds", published_surface_tags) {
    surface_fixture f(a_minute_ago());
    const auto grid = f.read();
    REQUIRE(grid.success);

    ores::marketdata::messaging::get_published_fx_vol_surface_request q;
    q.blueprint_id = f.blueprint_id();
    q.as_of = f.published_at();
    q.strike = "ATM";
    const auto slice =
        ores::marketdata::service::app::fx_vol_surface_published_reader::read_published(*f.party,
                                                                                        q);

    INFO("message: " << slice.message);
    REQUIRE(slice.success);
    CHECK(slice.grid.strikes == std::vector<std::string>{"ATM"});
    REQUIRE(slice.grid.points.size() == 2);
    // Each expiry's ATM point, checked against the grid's own point for that pair.
    const auto volatility_at = [&](const std::string& expiry) {
        const auto point = std::ranges::find_if(grid.grid.points, [&](const auto& p) {
            return p.expiry == expiry && p.strike == "ATM";
        });
        REQUIRE(point != grid.grid.points.end());
        return point->volatility;
    };
    for (const auto& point : slice.grid.points) {
        CHECK(point.strike == "ATM");
        CHECK(point.volatility == volatility_at(point.expiry));
    }
}

TEST_CASE("a_slice_the_surface_does_not_hold_is_refused_in_words", published_surface_tags) {
    surface_fixture f(a_minute_ago());

    ores::marketdata::messaging::get_published_fx_vol_surface_request q;
    q.blueprint_id = f.blueprint_id();
    q.as_of = f.published_at();
    q.expiry = "2Y";
    const auto resp =
        ores::marketdata::service::app::fx_vol_surface_published_reader::read_published(*f.party,
                                                                                        q);

    CHECK(resp.success == false);
    CHECK(resp.message.find("no expiry") != std::string::npos);
    CHECK(resp.grid.points.empty());
}
