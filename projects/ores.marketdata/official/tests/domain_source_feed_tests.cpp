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
#include <optional>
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
        return std::vector<std::string>{"AUD", "HRK"};
    }
    std::expected<std::vector<published_fixing>, std::string>
    fixings(std::string_view, year_month_day from, year_month_day to) override {
        asked.emplace_back(from, to);
        return published;
    }
    /// A cached answer's body is the day of December the publisher gave AUD a value on.
    std::expected<std::vector<published_fixing>, std::string>
    parse(std::string_view, std::string_view body) override {
        parsed.emplace_back(body);
        const auto d = static_cast<std::uint32_t>(std::stoul(std::string(body)));
        return std::vector<published_fixing>{{dec(d), "AUD", "1.5"}};
    }
    std::vector<std::string> parsed;

private:
    static constexpr year_month_day dec(std::uint32_t d) {
        return year_month_day{year{2026}, month{12}, std::chrono::day{d}};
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

/// Reads the universe, then demands the one currency the recording fetcher publishes, which the
/// store holds through @p held when it holds any of it.
void demand_aud(source_feed& feed, std::optional<year_month_day> held = std::nullopt) {
    REQUIRE(feed.load_universe().has_value());
    ores::marketdata::messaging::adapter_demand_request request;
    request.ids.push_back({"currency", "AUD", "fixing"});
    if (held)
        request.held_through.push_back({{"currency", "AUD", "fixing"}, *held});
    REQUIRE(feed.demand(request).accepted.size() == 1);
}

/// Demands AUD as demand_aud does, once the store has had its time to take what was sent, and
/// answers how many ids the feed sends again.
std::size_t demand_aud_once_settled(source_feed& feed,
                                    std::optional<year_month_day> held = std::nullopt) {
    ores::marketdata::messaging::adapter_demand_request request;
    request.ids.push_back({"currency", "AUD", "fixing"});
    if (held)
        request.held_through.push_back({{"currency", "AUD", "fixing"}, *held});
    std::size_t resent = 0;
    REQUIRE(feed.demand(request, steady_clock::now() + source_feed::settle_time, &resent)
                .accepted.size() == 1);
    return resent;
}

/// A cache of one answer a day, from the first to the fourth of December, that records the
/// days it was asked from.
struct day_cache {
    std::vector<year_month_day> asked;

    source_feed::cache_read_fn reader() {
        return
            [this](year_month_day from,
                   year_month_day to) -> std::expected<std::optional<cached_answer>, std::string> {
                asked.push_back(from);
                for (std::uint32_t d = 1; d <= 4; ++d)
                    if (dec(d) >= from && dec(d) <= to)
                        return cached_answer{std::to_string(d), dec(d), dec(d)};
                return std::nullopt;
            };
    }
};

}

TEST_CASE("a_store_that_holds_the_cache_asks_the_publisher_only_for_the_days_after_it",
          "[domain][source_feed]") {
    recording_fetcher fetcher;
    day_cache cache;
    source_feed feed(ecb_source(), fetcher, 10);
    demand_aud(feed, dec(4));
    feed.set_horizon(cache_horizon{"marketdata.public_history_ecb", dec(4)});

    const auto sent = feed.refresh(dec(5), [](const auto&) {}, cache.reader());

    REQUIRE(sent.has_value());
    CHECK(cache.asked.empty());
    REQUIRE(fetcher.asked.size() == 1);
    CHECK(fetcher.asked.front().first == dec(5));
    CHECK(fetcher.asked.front().second == dec(5));
}

TEST_CASE("a_store_that_holds_nothing_replays_the_cache_through_the_fetchers_parser",
          "[domain][source_feed]") {
    recording_fetcher fetcher;
    day_cache cache;
    source_feed feed(ecb_source(), fetcher, 10);
    demand_aud(feed);
    feed.set_horizon(cache_horizon{"marketdata.public_history_ecb", dec(4)});
    std::vector<year_month_day> ticks;

    const auto sent = feed.refresh(
        dec(5),
        [&](const auto& tick) { ticks.push_back(year_month_day{floor<days>(tick.vendor_time)}); },
        cache.reader());

    REQUIRE(sent.has_value());
    CHECK(*sent == 4);
    CHECK(fetcher.parsed == std::vector<std::string>{"1", "2", "3", "4"});
    CHECK(ticks == std::vector<year_month_day>{dec(1), dec(2), dec(3), dec(4)});
    REQUIRE(fetcher.asked.size() == 1);
    CHECK(fetcher.asked.front().first == dec(5));
}

TEST_CASE("a_store_that_stops_before_the_horizon_replays_only_the_days_after_it",
          "[domain][source_feed]") {
    recording_fetcher fetcher;
    day_cache cache;
    source_feed feed(ecb_source(), fetcher, 10);
    demand_aud(feed, dec(2));
    feed.set_horizon(cache_horizon{"marketdata.public_history_ecb", dec(4)});

    const auto sent = feed.refresh(dec(5), [](const auto&) {}, cache.reader());

    REQUIRE(sent.has_value());
    CHECK(*sent == 2);
    REQUIRE_FALSE(cache.asked.empty());
    CHECK(cache.asked.front() == dec(3));
}

TEST_CASE("a_refused_cache_sends_nothing_and_asks_the_publisher_for_nothing",
          "[domain][source_feed]") {
    recording_fetcher fetcher;
    source_feed feed(ecb_source(), fetcher, 10);
    demand_aud(feed);
    feed.set_horizon(cache_horizon{"marketdata.public_history_ecb", dec(4)});
    std::size_t ticks = 0;

    const auto sent = feed.refresh(
        dec(5),
        [&](const auto&) { ++ticks; },
        [](year_month_day,
           year_month_day) -> std::expected<std::optional<cached_answer>, std::string> {
            return std::unexpected("the terms of the licence ecb have not been accepted");
        });

    REQUIRE_FALSE(sent.has_value());
    CHECK(sent.error().find("ecb") != std::string::npos);
    CHECK(ticks == 0);
    CHECK(fetcher.asked.empty());
}

TEST_CASE("a_replayed_cache_is_not_replayed_on_the_next_poll", "[domain][source_feed]") {
    recording_fetcher fetcher;
    day_cache cache;
    source_feed feed(ecb_source(), fetcher, 10);
    demand_aud(feed);
    feed.set_horizon(cache_horizon{"marketdata.public_history_ecb", dec(4)});
    REQUIRE(feed.refresh(dec(5), [](const auto&) {}, cache.reader()).has_value());
    cache.asked.clear();

    const auto sent = feed.refresh(dec(6), [](const auto&) {}, cache.reader());

    REQUIRE(sent.has_value());
    CHECK(cache.asked.empty());
}

TEST_CASE("a_fixing_the_store_did_not_take_is_sent_again_from_where_the_store_stops",
          "[domain][source_feed]") {
    recording_fetcher fetcher;
    day_cache cache;
    source_feed feed(ecb_source(), fetcher, 10);
    demand_aud(feed);
    feed.set_horizon(cache_horizon{"marketdata.public_history_ecb", dec(4)});
    REQUIRE(feed.refresh(dec(5), [](const auto&) {}, cache.reader()) == 4U);
    // The store took the first two days and dropped the rest. The first demand sees it move,
    // and the second sees it stand still.
    CHECK(demand_aud_once_settled(feed, dec(2)) == 0);
    CHECK(demand_aud_once_settled(feed, dec(2)) == 1);
    cache.asked.clear();

    std::vector<year_month_day> sent;
    const auto ticks = feed.refresh(
        dec(5),
        [&](const auto& tick) { sent.push_back(year_month_day{floor<days>(tick.vendor_time)}); },
        cache.reader());

    REQUIRE(ticks.has_value());
    CHECK(sent == std::vector<year_month_day>{dec(3), dec(4)});
    REQUIRE_FALSE(cache.asked.empty());
    CHECK(cache.asked.front() == dec(3));
}

TEST_CASE("a_store_that_is_still_taking_what_was_sent_is_not_sent_it_again",
          "[domain][source_feed]") {
    recording_fetcher fetcher;
    day_cache cache;
    source_feed feed(ecb_source(), fetcher, 10);
    demand_aud(feed);
    feed.set_horizon(cache_horizon{"marketdata.public_history_ecb", dec(4)});
    REQUIRE(feed.refresh(dec(5), [](const auto&) {}, cache.reader()) == 4U);

    CHECK(demand_aud_once_settled(feed, dec(1)) == 0);
    CHECK(demand_aud_once_settled(feed, dec(2)) == 0);
    CHECK(demand_aud_once_settled(feed, dec(4)) == 0);
    CHECK(demand_aud_once_settled(feed, dec(4)) == 0);
}

TEST_CASE("a_fixing_sent_a_moment_ago_is_not_taken_as_lost", "[domain][source_feed]") {
    recording_fetcher fetcher;
    day_cache cache;
    source_feed feed(ecb_source(), fetcher, 10);
    demand_aud(feed);
    feed.set_horizon(cache_horizon{"marketdata.public_history_ecb", dec(4)});
    REQUIRE(feed.refresh(dec(5), [](const auto&) {}, cache.reader()) == 4U);
    cache.asked.clear();

    demand_aud(feed);
    demand_aud(feed);
    const auto ticks = feed.refresh(dec(5), [](const auto&) {}, cache.reader());

    CHECK(ticks == 0U);
    CHECK(cache.asked.empty());
}

TEST_CASE("an_id_the_store_never_takes_is_sent_again_a_bounded_number_of_times",
          "[domain][source_feed]") {
    recording_fetcher fetcher;
    day_cache cache;
    source_feed feed(ecb_source(), fetcher, 10);
    demand_aud(feed);
    feed.set_horizon(cache_horizon{"marketdata.public_history_ecb", dec(4)});
    REQUIRE(feed.refresh(dec(5), [](const auto&) {}, cache.reader()) == 4U);

    int resends = 0;
    for (int round = 0; round < source_feed::resend_limit + 3; ++round) {
        resends += static_cast<int>(demand_aud_once_settled(feed));
        REQUIRE(feed.refresh(dec(5), [](const auto&) {}, cache.reader()).has_value());
    }

    CHECK(resends == source_feed::resend_limit);
}

TEST_CASE("an_uncached_source_starts_the_day_after_the_store_stops", "[domain][source_feed]") {
    recording_fetcher fetcher;
    source_feed feed(ecb_source(), fetcher, 10);
    demand_aud(feed, dec(1));
    feed.set_horizon(std::nullopt);

    const auto sent = feed.refresh(dec(5), [](const auto&) {});

    REQUIRE(sent.has_value());
    REQUIRE(fetcher.asked.size() == 1);
    CHECK(fetcher.asked.front().first == dec(2));
}

TEST_CASE("a_fixing_its_publisher_states_days_late_is_still_sent", "[domain][source_feed]") {
    recording_fetcher fetcher;
    source_feed feed(ecb_source(), fetcher, 10);
    demand_aud(feed, dec(3));
    feed.set_horizon(std::nullopt);
    std::vector<year_month_day> sent_days;
    const auto record = [&](const auto& tick) {
        sent_days.push_back(year_month_day{floor<days>(tick.vendor_time)});
    };

    REQUIRE(feed.refresh(dec(5), record).has_value());
    REQUIRE(feed.refresh(dec(6), record).has_value());
    REQUIRE(feed.refresh(dec(6), record).has_value());
    REQUIRE(sent_days.empty());

    fetcher.published = {{dec(4), "AUD", "1.5"}};
    REQUIRE(feed.refresh(dec(7), record).has_value());

    CHECK(sent_days == std::vector<year_month_day>{dec(4)});
    CHECK(fetcher.asked.back().first == dec(4));
}

TEST_CASE("a_fixing_already_sent_is_not_sent_by_a_later_read_of_its_day", "[domain][source_feed]") {
    recording_fetcher fetcher;
    source_feed feed(ecb_source(), fetcher, 10);
    demand_aud(feed, dec(3));
    feed.set_horizon(std::nullopt);
    fetcher.published = {{dec(4), "AUD", "1.5"}};
    std::size_t sent = 0;
    const auto count = [&](const auto&) {
        ++sent;
    };

    REQUIRE(feed.refresh(dec(5), count).has_value());
    REQUIRE(feed.refresh(dec(5), count).has_value());
    REQUIRE(feed.refresh(dec(6), count).has_value());

    CHECK(sent == 1);
}

TEST_CASE("an_id_its_publisher_stopped_stating_does_not_widen_the_next_window",
          "[domain][source_feed]") {
    recording_fetcher fetcher;
    source_feed feed(ecb_source(), fetcher, 10);
    REQUIRE(feed.load_universe().has_value());
    ores::marketdata::messaging::adapter_demand_request request;
    request.ids.push_back({"currency", "AUD", "fixing"});
    request.ids.push_back({"currency", "HRK", "fixing"});
    request.held_through.push_back({{"currency", "AUD", "fixing"}, dec(3)});
    request.held_through.push_back({{"currency", "HRK", "fixing"}, dec(1)});
    REQUIRE(feed.demand(request).accepted.size() == 2);
    feed.set_horizon(std::nullopt);
    fetcher.published = {{dec(4), "AUD", "1.5"}};

    REQUIRE(feed.refresh(dec(5), [](const auto&) {}).has_value());
    REQUIRE(feed.refresh(dec(5), [](const auto&) {}).has_value());

    REQUIRE(fetcher.asked.size() == 2);
    CHECK(fetcher.asked.front().first == dec(2));
    CHECK(fetcher.asked.back().first == dec(4));
}

TEST_CASE("a_fixing_dated_after_today_settles_no_day_that_is_still_open", "[domain][source_feed]") {
    recording_fetcher fetcher;
    source_feed feed(ecb_source(), fetcher, 10);
    REQUIRE(feed.load_universe().has_value());
    ores::marketdata::messaging::adapter_demand_request request;
    request.ids.push_back({"currency", "AUD", "fixing"});
    request.ids.push_back({"currency", "HRK", "fixing"});
    request.held_through.push_back({{"currency", "AUD", "fixing"}, dec(3)});
    request.held_through.push_back({{"currency", "HRK", "fixing"}, dec(1)});
    REQUIRE(feed.demand(request).accepted.size() == 2);
    feed.set_horizon(std::nullopt);
    // A publisher that dates a value ahead of the calendar says nothing about the days
    // between today and that date.
    fetcher.published = {{dec(9), "AUD", "1.5"}};

    REQUIRE(feed.refresh(dec(5), [](const auto&) {}).has_value());
    REQUIRE(feed.refresh(dec(6), [](const auto&) {}).has_value());

    REQUIRE(fetcher.asked.size() == 2);
    CHECK(fetcher.asked.back().first == dec(5));
    CHECK(fetcher.asked.back().second == dec(6));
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
