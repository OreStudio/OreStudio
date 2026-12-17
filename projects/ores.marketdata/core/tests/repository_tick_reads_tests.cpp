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
#include "ores.logging/logger.hpp"
#include "ores.marketdata.api/domain/market_observation.hpp"
#include "ores.marketdata.api/generators/market_observation_generator.hpp"
#include "ores.marketdata.api/generators/market_series_generator.hpp"
#include "ores.marketdata.core/repository/market_observation_repository.hpp"
#include "ores.marketdata.core/repository/market_series_repository.hpp"
#include "ores.marketdata.core/repository/tick_coords_repository.hpp"
#include "ores.platform/time/datetime.hpp"
#include "ores.testing/database_helper.hpp"
#include "ores.testing/make_generation_context.hpp"
#include "test_helpers.hpp"
#include "tick_test_support.hpp"
#include <boost/uuid/random_generator.hpp>
#include <boost/uuid/uuid_io.hpp>
#include <algorithm>
#include <catch2/catch_test_macros.hpp>
#include <chrono>
#include <set>
#include <string>
#include <vector>

namespace {

using namespace ores::marketdata::generators;
using ores::marketdata::repository::market_observation_repository;
using ores::marketdata::repository::market_series_repository;
using ores::marketdata::repository::tick_coords_repository;
using ores::marketdata::repository::tick_datum;
using ores::testing::database_helper;

using ores::marketdata::tests::insert_tick;
using ores::marketdata::tests::party_context;
using ores::marketdata::tests::stream_of;
using ores::marketdata::tests::subscribe;

/// The number of the series' own datum in the tick dictionary, assigned if it has none.
int repository_tick_reads_number_of(const ores::database::context& owner,
                                    const ores::marketdata::domain::market_series& s) {
    return tick_coords_repository{}.resolve(
        owner, ores::marketdata::tests::stream_of(s.provider_code, s.oresmd_uri), s.oresmd_uri);
}

/// Gives @p s a URI that names this run only, so the shared store holds no tick of an earlier
/// run on its stream and the reads see only what the test wrote.
ores::marketdata::domain::market_series
repository_tick_reads_unique_series(ores::marketdata::domain::market_series s) {
    auto name = boost::uuids::to_string(s.id);
    std::erase(name, '-');
    s.oresmd_uri = "oresmd://ir/EUR?type=fixing&index=ibor&name=T" + name;
    s.series_subclass = "index_fixing";
    s.probability_measure = "physical";
    return s;
}

}

TEST_CASE("a_tick_is_the_point_of_a_series_without_coordinates", "[repository][ticks]") {
    database_helper h;
    auto ctx = ores::testing::make_generation_context(h);
    auto s = repository_tick_reads_unique_series(generate_synthetic_market_series(ctx));
    market_series_repository{}.write(h.context(), s);
    subscribe(h, s.party_id, s.provider_code);

    const auto t0 = now_second();
    const auto owner = party_context(h, s.party_id);
    const auto number = repository_tick_reads_number_of(owner, s);
    insert_tick(owner, stream_of(s.provider_code, s.oresmd_uri), number, t0, 1.0845);

    const auto points =
        market_observation_repository{}.read_as_of(owner, s.id, t0 + std::chrono::minutes(1));
    REQUIRE(points.size() == 1);
    CHECK(points.front().oresmd_uri == s.oresmd_uri);
    CHECK(points.front().value == "1.0845");
    CHECK(points.front().observation_datetime == t0);
    CHECK(points.front().source.empty());
}

TEST_CASE("a_snapshot_reads_the_latest_tick_of_each_coordinate_at_or_before_the_instant",
          "[repository][ticks]") {
    database_helper h;
    auto ctx = ores::testing::make_generation_context(h);
    auto s = repository_tick_reads_unique_series(generate_synthetic_market_series(ctx));
    market_series_repository{}.write(h.context(), s);
    subscribe(h, s.party_id, s.provider_code);

    const auto owner = party_context(h, s.party_id);
    const auto spot = "oresmd://fx/" + boost::uuids::to_string(s.id) +
                      "?type=quote&instrument=fx_spot&quote=rate&maturity=SPOT";
    const auto year = "oresmd://fx/" + boost::uuids::to_string(s.id) +
                      "?type=quote&instrument=fx_spot&quote=rate&maturity=1Y";
    const auto stream = stream_of(s.provider_code, s.oresmd_uri);
    tick_coords_repository numbers;
    const auto spot_number = numbers.resolve(owner, stream, spot);
    const auto year_number = numbers.resolve(owner, stream, year);
    CHECK(spot_number == 1);
    CHECK(year_number == 2);
    CHECK(numbers.resolve(owner, stream, spot) == spot_number);

    const auto t0 = now_second();
    insert_tick(owner, stream_of(s.provider_code, s.oresmd_uri), spot_number, t0, 1.0);
    insert_tick(owner,
                stream_of(s.provider_code, s.oresmd_uri),
                spot_number,
                t0 + std::chrono::seconds(10),
                2.0);
    insert_tick(owner,
                stream_of(s.provider_code, s.oresmd_uri),
                year_number,
                t0 + std::chrono::seconds(5),
                3.0);
    insert_tick(owner,
                stream_of(s.provider_code, s.oresmd_uri),
                year_number,
                t0 + std::chrono::seconds(30),
                4.0);

    const auto points =
        market_observation_repository{}.read_as_of(owner, s.id, t0 + std::chrono::seconds(20));
    REQUIRE(points.size() == 2);
    for (const auto& p : points) {
        if (p.oresmd_uri == spot)
            CHECK(p.value == "2");
        else if (p.oresmd_uri == year)
            CHECK(p.value == "3");
        else
            FAIL("an unexpected coordinate: " << p.oresmd_uri);
    }
}

TEST_CASE("a_tick_of_another_party_is_not_in_the_snapshot", "[repository][ticks]") {
    database_helper h;
    auto ctx = ores::testing::make_generation_context(h);
    auto s = repository_tick_reads_unique_series(generate_synthetic_market_series(ctx));
    market_series_repository{}.write(h.context(), s);
    subscribe(h, s.party_id, s.provider_code);

    const auto t0 = now_second();
    const auto owner = party_context(h, s.party_id);
    insert_tick(owner,
                stream_of(s.provider_code, s.oresmd_uri),
                repository_tick_reads_number_of(owner, s),
                t0,
                1.5);

    const auto stranger = boost::uuids::random_generator{}();
    const auto points = market_observation_repository{}.read_as_of(
        party_context(h, stranger), s.id, t0 + std::chrono::minutes(1));
    CHECK(points.empty());
}

TEST_CASE("an_observation_row_wins_a_tie_with_a_tick_at_the_same_instant", "[repository][ticks]") {
    database_helper h;
    auto ctx = ores::testing::make_generation_context(h);
    auto s = repository_tick_reads_unique_series(generate_synthetic_market_series(ctx));
    market_series_repository{}.write(h.context(), s);
    subscribe(h, s.party_id, s.provider_code);

    const auto t0 = now_second();
    auto observed = generate_synthetic_market_observation(ctx);
    observed.series_id = s.id;
    observed.party_id = s.party_id;
    observed.oresmd_uri = s.oresmd_uri;
    observed.observation_datetime = t0;
    observed.value = "1.0";
    observed.source = "feed.test";
    market_observation_repository{}.insert(h.context(), observed);

    const auto owner = party_context(h, s.party_id);
    const auto number = repository_tick_reads_number_of(owner, s);
    insert_tick(owner, stream_of(s.provider_code, s.oresmd_uri), number, t0, 1.0);

    const auto points =
        market_observation_repository{}.read_as_of(owner, s.id, t0 + std::chrono::minutes(1));
    REQUIRE(points.size() == 1);
    CHECK(points.front().id == observed.id);
    CHECK(points.front().source == "feed.test");
}

TEST_CASE("each_bucket_of_the_evolution_reads_the_latest_tick_at_its_boundary",
          "[repository][ticks]") {
    database_helper h;
    auto ctx = ores::testing::make_generation_context(h);
    auto s = repository_tick_reads_unique_series(generate_synthetic_market_series(ctx));
    market_series_repository{}.write(h.context(), s);
    subscribe(h, s.party_id, s.provider_code);

    const auto t0 = now_second();
    const auto owner = party_context(h, s.party_id);
    const auto number = repository_tick_reads_number_of(owner, s);
    insert_tick(owner, stream_of(s.provider_code, s.oresmd_uri), number, t0, 1.0);
    insert_tick(owner,
                stream_of(s.provider_code, s.oresmd_uri),
                number,
                t0 + std::chrono::minutes(10),
                2.0);

    const auto buckets = market_observation_repository{}.read_as_of_buckets(
        owner, s.id, t0 + std::chrono::minutes(20), std::chrono::minutes(10), 3);
    REQUIRE(buckets.size() == 3);
    for (const auto& bucket : buckets)
        REQUIRE(bucket.size() == 1);
    CHECK(buckets[0].front().value == "1");
    CHECK(buckets[1].front().value == "2");
    CHECK(buckets[2].front().value == "2");
}

TEST_CASE("the_instants_of_a_series_are_the_times_of_its_ticks", "[repository][ticks]") {
    database_helper h;
    auto ctx = ores::testing::make_generation_context(h);
    auto s = repository_tick_reads_unique_series(generate_synthetic_market_series(ctx));
    market_series_repository{}.write(h.context(), s);
    subscribe(h, s.party_id, s.provider_code);

    const auto t0 = now_second();
    const auto owner = party_context(h, s.party_id);
    const auto number = repository_tick_reads_number_of(owner, s);
    insert_tick(owner, stream_of(s.provider_code, s.oresmd_uri), number, t0, 1.0);
    insert_tick(
        owner, stream_of(s.provider_code, s.oresmd_uri), number, t0 + std::chrono::seconds(5), 2.0);

    market_observation_repository repo;
    const auto all = repo.read_instants(
        owner, s.id, t0 - std::chrono::seconds(1), t0 + std::chrono::seconds(10), {}, 10);
    REQUIRE(all.size() == 2);
    CHECK(all[0].as_of == t0);
    REQUIRE(all[0].points.size() == 1);
    CHECK(all[0].points.front().value == "1");
    CHECK(all[1].as_of == t0 + std::chrono::seconds(5));
    CHECK(all[1].points.front().value == "2");

    const auto stated = repo.read_instants(owner,
                                           s.id,
                                           t0 - std::chrono::seconds(1),
                                           t0 + std::chrono::seconds(10),
                                           {t0 + std::chrono::seconds(5)},
                                           10);
    REQUIRE(stated.size() == 1);
    CHECK(stated.front().points.front().value == "2");
}

TEST_CASE("a_party_with_only_a_derived_right_computes_from_ticks_and_does_not_read_them",
          "[repository][ticks]") {
    database_helper h;
    auto ctx = ores::testing::make_generation_context(h);
    auto s = repository_tick_reads_unique_series(generate_synthetic_market_series(ctx));
    market_series_repository{}.write(h.context(), s);
    subscribe(h, s.party_id, s.provider_code, false, false, true);

    const auto t0 = now_second();
    const auto owner = party_context(h, s.party_id);
    const auto number = repository_tick_reads_number_of(owner, s);
    insert_tick(owner, stream_of(s.provider_code, s.oresmd_uri), number, t0, 1.5);

    market_observation_repository repo;
    CHECK(repo.read_as_of(owner, s.id, t0 + std::chrono::minutes(1)).size() == 1);
    const auto every = repo.read_as_of_all(owner, t0 + std::chrono::minutes(1));
    CHECK(std::ranges::count_if(every, [&](const auto& o) { return o.series_id == s.id; }) == 1);
    const auto buckets = repo.read_as_of_buckets(
        owner, s.id, t0 + std::chrono::minutes(1), std::chrono::minutes(1), 2);
    REQUIRE(buckets.size() == 2);
    CHECK(buckets[0].empty());
    CHECK(buckets[1].empty());
}

TEST_CASE("a_party_with_no_subscription_reads_its_own_observations_and_no_tick",
          "[repository][ticks]") {
    database_helper h;
    auto ctx = ores::testing::make_generation_context(h);
    auto s = repository_tick_reads_unique_series(generate_synthetic_market_series(ctx));
    market_series_repository{}.write(h.context(), s);

    const auto t0 = now_second();
    auto observed = generate_synthetic_market_observation(ctx);
    observed.series_id = s.id;
    observed.party_id = s.party_id;
    observed.oresmd_uri = s.oresmd_uri;
    observed.observation_datetime = t0;
    observed.value = "1.0";
    observed.source = "feed.test";
    market_observation_repository{}.insert(h.context(), observed);

    const auto owner = party_context(h, s.party_id);
    const auto number = repository_tick_reads_number_of(owner, s);
    insert_tick(
        owner, stream_of(s.provider_code, s.oresmd_uri), number, t0 + std::chrono::seconds(5), 2.0);

    market_observation_repository repo;
    const auto as_of = t0 + std::chrono::minutes(1);

    const auto points = repo.read_as_of(owner, s.id, as_of);
    REQUIRE(points.size() == 1);
    CHECK(points.front().id == observed.id);

    std::vector<ores::marketdata::domain::market_observation> mine;
    for (const auto& o : repo.read_as_of_all(owner, as_of))
        if (o.series_id == s.id)
            mine.push_back(o);
    REQUIRE(mine.size() == 1);
    CHECK(mine.front().id == observed.id);

    const auto buckets = repo.read_as_of_buckets(owner, s.id, as_of, std::chrono::minutes(1), 1);
    REQUIRE(buckets.size() == 1);
    REQUIRE(buckets.front().size() == 1);
    CHECK(buckets.front().front().id == observed.id);

    const auto instants = repo.read_instants(
        owner, s.id, t0 - std::chrono::seconds(1), t0 + std::chrono::seconds(10), {}, 10);
    REQUIRE(instants.size() == 1);
    CHECK(instants.front().as_of == t0);
}

TEST_CASE("the_numbers_of_many_datums_are_assigned_together_and_stay_the_same",
          "[repository][ticks]") {
    database_helper h;
    auto ctx = ores::testing::make_generation_context(h);
    auto first = repository_tick_reads_unique_series(generate_synthetic_market_series(ctx));
    auto second = repository_tick_reads_unique_series(generate_synthetic_market_series(ctx));
    market_series_repository{}.write(h.context(), first);
    market_series_repository{}.write(h.context(), second);
    subscribe(h, first.party_id, first.provider_code);
    subscribe(h, second.party_id, second.provider_code);
    const auto owner = party_context(h, first.party_id);

    // A URI may hold a comma, a quote and a backslash, which an array literal must carry.
    const std::string awkward = R"(oresmd://fx/a,"b"\c?type=quote&instrument=fx_spot&quote=rate)";
    const auto first_stream = stream_of(first.provider_code, first.oresmd_uri);
    const auto second_stream = stream_of(second.provider_code, second.oresmd_uri);
    tick_coords_repository numbers;
    const auto assigned = numbers.resolve_all(
        owner,
        {{first_stream, "oresmd://fx/b?type=quote&instrument=fx_spot&quote=rate"},
         {first_stream, "oresmd://fx/a?type=quote&instrument=fx_spot&quote=rate"},
         {second_stream, "oresmd://fx/b?type=quote&instrument=fx_spot&quote=rate"},
         {first_stream, awkward},
         {first_stream, "oresmd://fx/a?type=quote&instrument=fx_spot&quote=rate"}});
    REQUIRE(assigned.size() == 5);

    // The numbers of a stream are distinct and start at 1. Which URI gets which is the order of
    // the database, so the test does not state it.
    CHECK(assigned[4] == assigned[1]);
    CHECK(assigned[2] == 1);
    std::set<int> of_first{assigned[0], assigned[1], assigned[3]};
    CHECK(of_first == std::set<int>{1, 2, 3});

    // A second call finds the same numbers, and a new datum takes the next one.
    const auto again = numbers.resolve_all(
        owner,
        {{first_stream, "oresmd://fx/b?type=quote&instrument=fx_spot&quote=rate"},
         {first_stream, "oresmd://fx/new?type=quote&instrument=fx_spot&quote=rate"}});
    CHECK(again[0] == assigned[0]);
    CHECK(again[1] == 4);
    CHECK(numbers.resolve_all(owner, {}).empty());
}
