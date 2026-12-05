/* -*- mode: c++; tab-width: 4; c-basic-offset: 4 -*-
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
#include "ores.marketdata.official/domain/source_feed.hpp"
#include <catch2/catch_test_macros.hpp>
#include <chrono>
#include <string>
#include <utility>
#include <vector>

namespace {

using namespace ores::marketdata::official::domain;
using namespace std::chrono;

/// A publisher that answers from memory and records the window it was asked for, so a test
/// reads the days a feed asked for rather than the days it meant to ask for.
class recording_fetcher final : public fetcher {
public:
    std::vector<published_fixing> published;
    std::vector<std::pair<year_month_day, year_month_day>> asked;

    std::string_view adapter_code() const override {
        return "frankfurter";
    }
    std::string_view id_scheme() const override {
        return "currency";
    }
    std::string_view field() const override {
        return "fixing";
    }
    std::expected<std::vector<std::string>, std::string> universe(std::string_view) override {
        return std::vector<std::string>{"AUD"};
    }
    std::expected<std::vector<published_fixing>, std::string>
    fixings(std::string_view, year_month_day from, year_month_day to) override {
        asked.emplace_back(from, to);
        return published;
    }
};

constexpr year_month_day dec(std::uint32_t d) {
    return year_month_day{year{2026}, month{12}, std::chrono::day{d}};
}

/// The day @p n days before the fifth of December, so a backfill window reads as a date.
year_month_day dec_before(std::int64_t n) {
    return year_month_day{sys_days{dec(5)} - days{n}};
}

/// The ECB's spot rates, the source whose history the cache holds.
hosted_source ecb_source() {
    return hosted_source{"ecb-fx", "ECB", "frankfurter", "ecb", std::nullopt};
}

/// Reads the universe, then demands the one currency the recording fetcher publishes.
void demand_aud(source_feed& feed) {
    REQUIRE(feed.load_universe().has_value());
    ores::marketdata::messaging::adapter_demand_request request;
    request.ids.push_back({"currency", "AUD", "fixing"});
    REQUIRE(feed.demand(request).accepted.size() == 1);
}

}

TEST_CASE("a_cached_source_asks_its_publisher_only_for_the_days_after_the_horizon",
          "[domain][source_feed]") {
    recording_fetcher fetcher;
    source_feed feed(ecb_source(), fetcher, 10);
    demand_aud(feed);
    feed.set_horizon(cache_horizon{"marketdata.public_history_ecb", dec(4)});

    const auto sent = feed.refresh(dec(5), [](const auto&) {});

    REQUIRE(sent.has_value());
    REQUIRE(fetcher.asked.size() == 1);
    CHECK(fetcher.asked.front().first == dec(5));
    CHECK(fetcher.asked.front().second == dec(5));
}

TEST_CASE("an_uncached_source_asks_its_publisher_for_the_backfill_window",
          "[domain][source_feed]") {
    recording_fetcher fetcher;
    source_feed feed(ecb_source(), fetcher, 10);
    demand_aud(feed);
    feed.set_horizon(std::nullopt);

    const auto sent = feed.refresh(dec(5), [](const auto&) {});

    REQUIRE(sent.has_value());
    REQUIRE(fetcher.asked.size() == 1);
    CHECK(fetcher.asked.front().first == dec_before(10));
    CHECK(fetcher.asked.front().second == dec(5));
}

TEST_CASE("a_horizon_ahead_of_today_refuses_the_read_rather_than_asking_for_no_days",
          "[domain][source_feed]") {
    recording_fetcher fetcher;
    source_feed feed(ecb_source(), fetcher, 10);
    demand_aud(feed);
    feed.set_horizon(cache_horizon{"marketdata.public_history_ecb", dec(10)});

    const auto sent = feed.refresh(dec(5), [](const auto&) {});

    REQUIRE_FALSE(sent.has_value());
    CHECK(sent.error().find("marketdata.public_history_ecb") != std::string::npos);
    CHECK(fetcher.asked.empty());
}

TEST_CASE("a_read_states_the_dataset_its_window_started_after", "[domain][source_feed]") {
    recording_fetcher fetcher;
    source_feed feed(ecb_source(), fetcher, 10);
    demand_aud(feed);
    feed.set_horizon(cache_horizon{"marketdata.public_history_ecb", dec(4)});

    const auto line = feed.read_statement(dec(5), dec(5));

    CHECK(line.find("marketdata.public_history_ecb") != std::string::npos);
    CHECK(line.find("2026-12-04") != std::string::npos);
    CHECK(line.find("backfill") == std::string::npos);
}

TEST_CASE("a_source_sharing_a_cached_publishers_code_through_another_adapter_has_no_cache",
          "[domain][source_feed]") {
    recording_fetcher fetcher;
    // The ECB's ESTR series carries the cached provider's code but is read by its own
    // adapter, and the cache holds no history of it: a publisher's code alone does not
    // name a cache.
    source_feed estr(
        hosted_source{"ecb-estr", "ECB", "ecb_portal", "ESTR", std::nullopt}, fetcher, 10);
    source_feed spot(ecb_source(), fetcher, 10);

    CHECK_FALSE(estr.cache_dataset().has_value());
    CHECK(spot.cache_dataset() == std::optional<std::string>{"marketdata.public_history_ecb"});
}
