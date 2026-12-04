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
#include "ores.marketdata.service/app/feed_health.hpp"
#include "ores.marketdata.service/app/feed_notices.hpp"
#include <catch2/catch_test_macros.hpp>

using namespace ores::marketdata::service::app;
using namespace std::chrono_literals;

namespace {

const auto watched_from = std::chrono::system_clock::time_point{1000h};

/// @p offset after the watch started.
std::chrono::system_clock::time_point watched_at(std::chrono::milliseconds offset) {
    return watched_from + offset;
}

}

TEST_CASE("an_end_of_day_source_silent_for_five_days_is_not_working", "[app][feed_health]") {
    const auto silent =
        silence_of("end_of_day", watched_at(1h), watched_from, watched_at(1h + 6 * 24h));

    CHECK(silent.judged);
    CHECK(silent.allowed == 5 * 24h);
    CHECK(silent.silent);
}

TEST_CASE("an_end_of_day_source_within_its_weekend_is_working", "[app][feed_health]") {
    // Thursday's close is still current on Tuesday morning, nearly five days later.
    const auto working =
        silence_of("end_of_day", watched_at(1h), watched_from, watched_at(1h + 4 * 24h));

    CHECK(working.judged);
    CHECK_FALSE(working.silent);
}

TEST_CASE("a_live_source_silent_for_seconds_is_not_working", "[app][feed_health]") {
    const auto silent = silence_of("real_time", watched_at(1s), watched_from, watched_at(7s));

    CHECK(silent.judged);
    CHECK(silent.allowed == 5s);
    CHECK(silent.silent);
}

TEST_CASE("a_service_that_states_no_cadence_is_not_judged", "[app][feed_health]") {
    const auto reference =
        silence_of("reference", std::nullopt, watched_from, watched_at(30 * 24h));

    CHECK_FALSE(reference.judged);
    CHECK_FALSE(reference.silent);
}

TEST_CASE("a_source_that_never_sent_is_judged_from_the_start_of_the_watch", "[app][feed_health]") {
    const auto early = silence_of("end_of_day", std::nullopt, watched_from, watched_at(1 * 24h));
    const auto late = silence_of("end_of_day", std::nullopt, watched_from, watched_at(6 * 24h));

    CHECK_FALSE(early.silent);
    CHECK(late.silent);
    CHECK(late.quiet_for == 6 * 24h);
}

TEST_CASE("the_silence_of_a_source_is_how_long_it_has_been_quiet", "[app][feed_health]") {
    const auto silence =
        silence_of("end_of_day", watched_at(1000h), watched_from, watched_at(1002h));

    CHECK(silence.quiet_for == 2h);
}

TEST_CASE("a_feed_that_never_stopped_is_not_a_fault", "[app][feed_health]") {
    CHECK(is_a_fault(feed_cause::delivering) == false);
    CHECK(is_a_fault(feed_cause::quiet_source));
    CHECK(is_a_fault(feed_cause::terms_not_accepted));
    CHECK(is_a_fault(feed_cause::ids_refused));
}

TEST_CASE("a_fault_is_told_when_it_starts_and_when_it_ends", "[app][feed_health]") {
    CHECK(notice_for(feed_cause::quiet_source, std::nullopt) == feed_notice_kind::stopped);
    CHECK(notice_for(feed_cause::delivering, std::nullopt) == feed_notice_kind::none);

    CHECK(notice_for(feed_cause::quiet_source, feed_cause::delivering) ==
          feed_notice_kind::stopped);
    CHECK(notice_for(feed_cause::quiet_source, feed_cause::quiet_source) == feed_notice_kind::none);
    CHECK(notice_for(feed_cause::delivering, feed_cause::quiet_source) ==
          feed_notice_kind::resumed);
    CHECK(notice_for(feed_cause::delivering, feed_cause::delivering) == feed_notice_kind::none);

    // One fault giving way to another is still one fault: no recovery is announced for it.
    CHECK(notice_for(feed_cause::ids_refused, feed_cause::terms_not_accepted) ==
          feed_notice_kind::none);
}

TEST_CASE("the_cause_names_the_terms_before_the_silence_they_cause", "[app][feed_health]") {
    const auto silent = silence_of("end_of_day", std::nullopt, watched_from, watched_at(30 * 24h));
    REQUIRE(silent.silent);

    // A provider whose terms are not accepted is never read, so its silence says nothing.
    CHECK(cause_of(true, 0, 0, silent) == feed_cause::terms_not_accepted);
    // A refused id is the catalogue disagreeing with the adapter, not a quiet source.
    CHECK(cause_of(false, 3, 1, silent) == feed_cause::ids_refused);
    CHECK(cause_of(false, 3, 3, silent) == feed_cause::quiet_source);
    CHECK(
        cause_of(
            false, 3, 3, silence_of("end_of_day", watched_at(1h), watched_from, watched_at(2h))) ==
        feed_cause::delivering);
}

TEST_CASE("the_cause_is_spelled_the_same_wherever_it_is_read", "[app][feed_health]") {
    CHECK(to_string(feed_cause::terms_not_accepted) == "terms_not_accepted");
    CHECK(to_string(feed_cause::ids_refused) == "ids_refused");
    CHECK(to_string(feed_cause::quiet_source) == "quiet_source");
    CHECK(to_string(feed_cause::delivering) == "delivering");
}

namespace {

feed_state quiet_feed(const std::string& source, feed_cause cause) {
    feed_state feed;
    feed.source_name = source;
    feed.provider_code = "boc";
    feed.service = "end_of_day";
    feed.cause = cause;
    feed.quiet_for = 6 * 24h;
    feed.allowed = 5 * 24h;
    return feed;
}

}

TEST_CASE("a tenant hears only about the feeds its own parties route to", "[app][feed_notices]") {
    const std::vector<feed_state> feeds{quiet_feed("boc-fx", feed_cause::quiet_source)};
    const std::map<std::string, std::map<std::string, std::uint32_t>> consumers{
        {"tenant-a", {{"boc-fx", 2}}}, {"tenant-b", {{"other-feed", 1}}}};

    const auto states = tenant_states_of(feeds, consumers);

    REQUIRE(states.size() == 1);
    CHECK(states.front().tenant_id == "tenant-a");
    // The count is the number of parties left waiting, not a count of feeds.
    CHECK(states.front().parties == 2);
    CHECK(states.front().feed.source_name == "boc-fx");
}

TEST_CASE("a_feed_that_is_delivering_is_not_a_tenants_notice", "[app][feed_notices]") {
    const std::vector<feed_state> feeds{quiet_feed("boc-fx", feed_cause::delivering)};
    const std::map<std::string, std::map<std::string, std::uint32_t>> consumers{
        {"tenant-a", {{"boc-fx", 2}}}};

    CHECK(tenant_states_of(feeds, consumers).empty());
}

TEST_CASE("a_feed_no_party_of_the_tenant_routes_is_not_its_notice", "[app][feed_notices]") {
    const std::vector<feed_state> feeds{quiet_feed("boc-fx", feed_cause::quiet_source)};
    const std::map<std::string, std::map<std::string, std::uint32_t>> consumers{
        {"tenant-a", {{"boc-fx", 0}}}};

    CHECK(tenant_states_of(feeds, consumers).empty());
}

TEST_CASE("the_ask_names_what_the_tenant_raises_with_the_platform", "[app][feed_notices]") {
    CHECK(the_ask(feed_cause::terms_not_accepted).find("accept the publisher's terms") !=
          std::string::npos);
    CHECK(the_ask(feed_cause::ids_refused).find("reconcile") != std::string::npos);
    CHECK(the_ask(feed_cause::quiet_source).find("stopped publishing") != std::string::npos);
    CHECK(the_ask(feed_cause::delivering).empty());
}
