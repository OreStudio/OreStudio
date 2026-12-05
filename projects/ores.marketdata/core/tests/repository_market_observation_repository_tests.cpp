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
#include "ores.marketdata.api/domain/catalogue_ids.hpp"
#include "ores.marketdata.api/domain/market_observation.hpp"
#include "ores.marketdata.api/domain/market_observation_json_io.hpp" // IWYU pragma: keep.
#include "ores.marketdata.api/domain/observation_lineage.hpp"
#include "ores.marketdata.api/generators/market_observation_generator.hpp"
#include "ores.marketdata.api/generators/market_series_generator.hpp"
#include "ores.marketdata.api/generators/observation_lineage_generator.hpp"
#include "ores.marketdata.api/messaging/market_observation_protocol.hpp"
#include "ores.marketdata.core/repository/curve_snapshot_staleness.hpp"
#include "ores.marketdata.core/repository/market_observation_repository.hpp"
#include "ores.marketdata.core/repository/market_series_repository.hpp"
#include "ores.marketdata.core/repository/observation_lineage_repository.hpp"
#include "ores.platform/time/datetime.hpp"
#include "ores.testing/database_helper.hpp"
#include "ores.testing/make_generation_context.hpp"
#include "ores.utility/domain/protocol.hpp"
#include "ores.utility/streaming/std_vector.hpp" // IWYU pragma: keep.
#include "test_suite.hpp"
#include <boost/uuid/uuid_io.hpp>
#include <algorithm>
#include <catch2/catch_test_macros.hpp>
#include <cstddef>
#include <stdexcept>
#include <string>
#include <vector>

using namespace ores::logging;
using namespace ores::marketdata::generators;

using ores::testing::database_helper;
using ores::marketdata::repository::market_series_repository;
using ores::marketdata::repository::market_observation_repository;
using ores::marketdata::messaging::market_observations_filter;

TEST_CASE("insert_single_market_observation", "[repository]") {
    auto lg(make_logger(test_suite));

    database_helper h;
    auto ctx = ores::testing::make_generation_context(h);

    market_series_repository series_repo;
    auto s = generate_synthetic_market_series(ctx);
    series_repo.write(h.context(), s);

    market_observation_repository obs_repo;
    auto obs = generate_synthetic_market_observation(ctx);
    obs.series_id = s.id;
    ORES_LOG_SEV(lg, debug) << "Observation: " << obs;
    CHECK_NOTHROW(obs_repo.insert(h.context(), obs));
}

TEST_CASE("insert_multiple_market_observations", "[repository]") {
    auto lg(make_logger(test_suite));

    database_helper h;
    auto ctx = ores::testing::make_generation_context(h);

    market_series_repository series_repo;
    auto s = generate_synthetic_market_series(ctx);
    series_repo.write(h.context(), s);

    market_observation_repository obs_repo;
    auto observations = generate_synthetic_market_observations(5, ctx);
    for (auto& o : observations)
        o.series_id = s.id;
    ORES_LOG_SEV(lg, debug) << "Observations: " << observations;
    CHECK_NOTHROW(obs_repo.insert(h.context(), observations));
}

TEST_CASE("read_latest_market_observations_by_series", "[repository]") {
    auto lg(make_logger(test_suite));

    database_helper h;
    auto ctx = ores::testing::make_generation_context(h);

    market_series_repository series_repo;
    auto s = generate_synthetic_market_series(ctx);
    series_repo.write(h.context(), s);

    market_observation_repository obs_repo;
    auto written = generate_synthetic_market_observations(3, ctx);
    for (auto& o : written)
        o.series_id = s.id;
    obs_repo.insert(h.context(), written);

    auto read = obs_repo.read_latest_for_series(h.context(), s.id);
    ORES_LOG_SEV(lg, debug) << "Read observations: " << read;

    CHECK(read.size() == written.size());
    for (const auto& r : read)
        CHECK(r.series_id == s.id);
}

TEST_CASE("a_series_keeps_one_history_across_the_sources_that_produced_it", "[repository]") {
    database_helper h;
    auto ctx = ores::testing::make_generation_context(h);

    market_series_repository series_repo;
    auto s = generate_synthetic_market_series(ctx);
    series_repo.write(h.context(), s);

    market_observation_repository obs_repo;
    auto written = generate_synthetic_market_observations(2, ctx);
    for (auto& o : written)
        o.series_id = s.id;
    written[0].feed_id = ores::marketdata::domain::catalogue_ids::ore_import_feed_id();
    written[1].feed_id = ores::marketdata::domain::catalogue_ids::ore_derived_feed_id();
    obs_repo.insert(h.context(), written);

    const auto read = obs_repo.read_latest_for_series(h.context(), s.id);
    REQUIRE(read.size() == 2);
    CHECK(std::ranges::count_if(read, [](const auto& r) {
              return r.feed_id == ores::marketdata::domain::catalogue_ids::ore_import_feed_id();
          }) == 1);
    CHECK(std::ranges::count_if(read, [](const auto& r) {
              return r.feed_id == ores::marketdata::domain::catalogue_ids::ore_derived_feed_id();
          }) == 1);
}

namespace {

// The observation's own URI: one series, one maturity per row. The test only
// needs the rows to differ, so the tag is the maturity.
std::string datum_uri(const std::string& maturity) {
    // The grammar lower-cases a URI's coordinate values, so the helper does too:
    // a caller may spell the maturity either way and get the canonical string.
    std::string lower = maturity;
    for (auto& c : lower)
        c = static_cast<char>(std::tolower(static_cast<unsigned char>(c)));
    return "oresmd://ir/usd?type=quote&instrument=ir_swap&quote=ir_swap&metric=rate&maturity=" +
           lower;
}

ores::marketdata::domain::market_observation
make_observation(ores::utility::generation::generation_context& ctx,
                 const boost::uuids::uuid& series_id,
                 const std::string& maturity,
                 std::chrono::system_clock::time_point observation_datetime,
                 double value) {
    auto o = generate_synthetic_market_observation(ctx);
    o.series_id = series_id;
    o.oresmd_uri = datum_uri(maturity);
    o.observation_datetime = observation_datetime;
    o.value = std::to_string(value);
    return o;
}

// The cold annex row that stamps a point's provenance. A manual point carries
// no derivation config and reads no source series, so the two nullable columns
// are cleared and the source list is the empty JSON array the relaxed check
// admits; a derived point carries all three.
ores::marketdata::domain::observation_lineage
make_lineage(ores::utility::generation::generation_context& ctx,
             const ores::marketdata::domain::market_observation& obs,
             const std::string& point_source_kind) {
    auto l = generate_synthetic_observation_lineage(ctx);
    l.party_id = obs.party_id;
    l.series_id = obs.series_id;
    l.observation_datetime = obs.observation_datetime;
    l.oresmd_uri = obs.oresmd_uri;
    l.point_source_kind = point_source_kind;
    if (point_source_kind == "manual") {
        l.derivation_config_id = std::nullopt;
        l.source_as_of = std::nullopt;
        l.source_series_ids = "[]";
    } else {
        l.derivation_config_id = ctx.generate_uuid();
        l.source_as_of = ctx.past_timepoint();
        l.source_series_ids = R"(["00000000-0000-0000-0000-000000000001"])";
    }
    l.change_reason_code = "system.test";
    l.change_commentary = "curve point provenance test";
    return l;
}

// How a reader classifies a point's source kind: a point with no annex row is
// quoted, and an annex row names one of the other two. Kept here so the
// assertion reads the design's own vocabulary.
std::string
reported_source_kind(ores::marketdata::repository::observation_lineage_repository& lineage_repo,
                     const market_observation_repository::context& ctx,
                     const boost::uuids::uuid& series_id,
                     const ores::marketdata::domain::market_observation& obs) {
    const auto lineage = lineage_repo.read_latest_by_observation(
        ctx, series_id, obs.observation_datetime, obs.oresmd_uri);
    return lineage ? lineage->point_source_kind : std::string("quoted");
}

}

TEST_CASE("read_as_of_synchronous_publish", "[repository]") {
    auto lg(make_logger(test_suite));

    database_helper h;
    auto ctx = ores::testing::make_generation_context(h);

    market_series_repository series_repo;
    auto s = generate_synthetic_market_series(ctx);
    series_repo.write(h.context(), s);

    const auto now = std::chrono::system_clock::now();
    market_observation_repository obs_repo;
    obs_repo.insert(h.context(), make_observation(ctx, s.id, "SPOT-1M", now, 0.04));
    obs_repo.insert(h.context(), make_observation(ctx, s.id, "SPOT-3M", now, 0.041));
    obs_repo.insert(h.context(), make_observation(ctx, s.id, "SPOT-2Y", now, 0.038));

    // Phase-1 case: every point shares one observation_datetime.
    auto snapshot = obs_repo.read_as_of(h.context(), s.id, now + std::chrono::minutes(1));
    ORES_LOG_SEV(lg, debug) << "Snapshot: " << snapshot;

    CHECK(snapshot.size() == 3);
    for (const auto& o : snapshot)
        CHECK(o.series_id == s.id);
}

TEST_CASE("read_as_of_staggered_timestamps", "[repository]") {
    auto lg(make_logger(test_suite));

    database_helper h;
    auto ctx = ores::testing::make_generation_context(h);

    market_series_repository series_repo;
    auto s = generate_synthetic_market_series(ctx);
    series_repo.write(h.context(), s);

    const auto t0 = std::chrono::system_clock::now();
    const auto t1 = t0 + std::chrono::minutes(10);
    const auto t2 = t0 + std::chrono::minutes(20);

    market_observation_repository obs_repo;

    // SPOT-1M ticks three times; SPOT-3M ticks once early and stays stale; SPOT-2Y
    // only starts ticking at t1 -- proving the query works when points are staggered,
    // not synchronised (the general case any curve viewer must handle).
    obs_repo.insert(h.context(), make_observation(ctx, s.id, "SPOT-1M", t0, 0.0400));
    obs_repo.insert(h.context(), make_observation(ctx, s.id, "SPOT-1M", t1, 0.0401));
    obs_repo.insert(h.context(), make_observation(ctx, s.id, "spot-1m", t2, 0.0402));
    obs_repo.insert(h.context(), make_observation(ctx, s.id, "spot-3m", t0, 0.0410));
    obs_repo.insert(h.context(), make_observation(ctx, s.id, "spot-2y", t1, 0.0380));

    // As-of t0 + 1s: only spot-1m@t0 and spot-3m@t0 have ticked; spot-2y hasn't started.
    {
        auto snap = obs_repo.read_as_of(h.context(), s.id, t0 + std::chrono::seconds(1));
        ORES_LOG_SEV(lg, debug) << "As-of t0+1s: " << snap;
        CHECK(snap.size() == 2);
        for (const auto& o : snap) {
            if (o.oresmd_uri == datum_uri("spot-1m"))
                CHECK(o.value == "0.040000");
            else if (o.oresmd_uri == datum_uri("spot-3m"))
                CHECK(o.value == "0.041000");
            else
                FAIL("Unexpected datum at as-of t0+1s: " << o.oresmd_uri);
        }
    }

    // As-of t1 + 1s: spot-1m has advanced to its t1 tick, spot-3m is still stale at t0,
    // spot-2y has started ticking -- exactly the "one row per datum, latest
    // observation_datetime <= as_of" semantics, per coordinate independently.
    {
        auto snap = obs_repo.read_as_of(h.context(), s.id, t1 + std::chrono::seconds(1));
        ORES_LOG_SEV(lg, debug) << "As-of t1+1s: " << snap;
        CHECK(snap.size() == 3);
        for (const auto& o : snap) {
            if (o.oresmd_uri == datum_uri("spot-1m"))
                CHECK(o.value == "0.040100");
            else if (o.oresmd_uri == datum_uri("spot-3m"))
                CHECK(o.value == "0.041000");
            else if (o.oresmd_uri == datum_uri("spot-2y"))
                CHECK(o.value == "0.038000");
            else
                FAIL("Unexpected datum at as-of t1+1s: " << o.oresmd_uri);
        }
    }

    // Before any observation exists: empty snapshot, not an error.
    {
        auto snap = obs_repo.read_as_of(h.context(), s.id, t0 - std::chrono::hours(1));
        CHECK(snap.empty());
    }
}

TEST_CASE("read_as_of_buckets_curve_evolution", "[repository]") {
    auto lg(make_logger(test_suite));

    database_helper h;
    auto ctx = ores::testing::make_generation_context(h);

    market_series_repository series_repo;
    auto s = generate_synthetic_market_series(ctx);
    series_repo.write(h.context(), s);

    const auto t0 = std::chrono::system_clock::now();
    const auto t1 = t0 + std::chrono::minutes(30);
    const auto t2 = t0 + std::chrono::minutes(60);

    market_observation_repository obs_repo;
    obs_repo.insert(h.context(), make_observation(ctx, s.id, "SPOT-1M", t0, 0.0400));
    obs_repo.insert(h.context(), make_observation(ctx, s.id, "SPOT-1M", t1, 0.0401));
    obs_repo.insert(h.context(), make_observation(ctx, s.id, "spot-1m", t2, 0.0402));

    // Curve-evolution view: one snapshot every 30 minutes, 3 buckets ending just after t2 --
    // bucket generation and the per-bucket as-of reduction both happen in the database.
    auto buckets = obs_repo.read_as_of_buckets(
        h.context(), s.id, t2 + std::chrono::seconds(1), std::chrono::minutes(30), 3);
    ORES_LOG_SEV(lg, debug) << "Bucket snapshots: " << buckets;

    REQUIRE(buckets.size() == 3);
    REQUIRE(buckets[0].size() == 1);
    REQUIRE(buckets[1].size() == 1);
    REQUIRE(buckets[2].size() == 1);
    CHECK(buckets[0].front().value == "0.040000");
    CHECK(buckets[1].front().value == "0.040100");
    CHECK(buckets[2].front().value == "0.040200");
}

TEST_CASE("read_as_of_manual_point_is_readable_and_reports_manual", "[repository]") {
    auto lg(make_logger(test_suite));

    database_helper h;
    auto ctx = ores::testing::make_generation_context(h);

    market_series_repository series_repo;
    auto s = generate_synthetic_market_series(ctx);
    series_repo.write(h.context(), s);

    const auto t0 = std::chrono::system_clock::now();
    market_observation_repository obs_repo;
    ores::marketdata::repository::observation_lineage_repository lineage_repo;

    auto manual = make_observation(ctx, s.id, "SPOT-1M", t0, 0.0500);
    obs_repo.insert(h.context(), manual);
    const auto lineage = make_lineage(ctx, manual, "manual");
    lineage_repo.write(h.context(), lineage);

    const auto snapshot = obs_repo.read_as_of(h.context(), s.id, t0 + std::chrono::minutes(1));
    REQUIRE(snapshot.size() == 1);
    CHECK(snapshot.front().value == "0.050000");
    CHECK(snapshot.front().oresmd_uri == datum_uri("SPOT-1M"));

    // The annex is what reports the kind, and it names who keyed the point,
    // why, and the bitemporal instant it was keyed.
    const auto read = lineage_repo.read_latest_by_observation(
        h.context(), s.id, manual.observation_datetime, manual.oresmd_uri);
    REQUIRE(read.has_value());
    CHECK(read->point_source_kind == "manual");
    CHECK(read->modified_by == lineage.modified_by);
    CHECK(read->change_reason_code == "system.test");
    CHECK(read->change_commentary == "curve point provenance test");
    CHECK_FALSE(read->derivation_config_id.has_value());
    CHECK_FALSE(read->source_as_of.has_value());
    CHECK(read->source_series_ids == "[]");
}

TEST_CASE("read_as_of_derived_point_reports_derived", "[repository]") {
    auto lg(make_logger(test_suite));

    database_helper h;
    auto ctx = ores::testing::make_generation_context(h);

    market_series_repository series_repo;
    auto s = generate_synthetic_market_series(ctx);
    series_repo.write(h.context(), s);

    const auto t0 = std::chrono::system_clock::now();
    market_observation_repository obs_repo;
    ores::marketdata::repository::observation_lineage_repository lineage_repo;

    auto derived = make_observation(ctx, s.id, "SPOT-1M", t0, 0.0410);
    obs_repo.insert(h.context(), derived);
    lineage_repo.write(h.context(), make_lineage(ctx, derived, "derived"));

    const auto snapshot = obs_repo.read_as_of(h.context(), s.id, t0 + std::chrono::minutes(1));
    REQUIRE(snapshot.size() == 1);
    CHECK(snapshot.front().value == "0.041000");

    CHECK(reported_source_kind(lineage_repo, h.context(), s.id, derived) == "derived");
}

TEST_CASE("read_as_of_quoted_point_without_annex_row_reports_quoted", "[repository]") {
    auto lg(make_logger(test_suite));

    database_helper h;
    auto ctx = ores::testing::make_generation_context(h);

    market_series_repository series_repo;
    auto s = generate_synthetic_market_series(ctx);
    series_repo.write(h.context(), s);

    const auto t0 = std::chrono::system_clock::now();
    market_observation_repository obs_repo;
    ores::marketdata::repository::observation_lineage_repository lineage_repo;

    // A quoted tick: a hot observation row and nothing in the cold annex.
    auto quoted = make_observation(ctx, s.id, "SPOT-1M", t0, 0.0400);
    obs_repo.insert(h.context(), quoted);

    const auto snapshot = obs_repo.read_as_of(h.context(), s.id, t0 + std::chrono::minutes(1));
    REQUIRE(snapshot.size() == 1);
    CHECK(snapshot.front().value == "0.040000");

    CHECK_FALSE(lineage_repo
                    .read_latest_by_observation(
                        h.context(), s.id, quoted.observation_datetime, quoted.oresmd_uri)
                    .has_value());
    CHECK(reported_source_kind(lineage_repo, h.context(), s.id, quoted) == "quoted");
}

TEST_CASE("read_as_of_manual_point_wins_over_a_later_feed_write", "[repository]") {
    auto lg(make_logger(test_suite));

    database_helper h;
    auto ctx = ores::testing::make_generation_context(h);

    market_series_repository series_repo;
    auto s = generate_synthetic_market_series(ctx);
    series_repo.write(h.context(), s);

    const auto t0 = std::chrono::system_clock::now();
    const auto keyed_at = t0 + std::chrono::minutes(10);
    const auto feed_after = t0 + std::chrono::minutes(20);

    market_observation_repository obs_repo;
    ores::marketdata::repository::observation_lineage_repository lineage_repo;

    obs_repo.insert(h.context(), make_observation(ctx, s.id, "SPOT-1M", t0, 0.0400));
    auto manual = make_observation(ctx, s.id, "SPOT-1M", keyed_at, 0.0500);
    obs_repo.insert(h.context(), manual);
    lineage_repo.write(h.context(), make_lineage(ctx, manual, "manual"));
    // The automatic write that would silently undo the manual point.
    obs_repo.insert(h.context(), make_observation(ctx, s.id, "SPOT-1M", feed_after, 0.0450));

    // Before the manual point was keyed, the fed value stands.
    const auto before = obs_repo.read_as_of(h.context(), s.id, t0 + std::chrono::minutes(5));
    REQUIRE(before.size() == 1);
    CHECK(before.front().value == "0.040000");

    // After it, the manual point owns the coordinate whatever the feed writes.
    const auto after = obs_repo.read_as_of(h.context(), s.id, t0 + std::chrono::minutes(30));
    REQUIRE(after.size() == 1);
    CHECK(after.front().value == "0.050000");
    CHECK(after.front().value != "0.045000");

    // The bucketed evolution agrees from the manual write onward, and the
    // earlier bucket keeps the fed value.
    const auto buckets = obs_repo.read_as_of_buckets(
        h.context(), s.id, t0 + std::chrono::minutes(30), std::chrono::minutes(10), 4);
    REQUIRE(buckets.size() == 4);
    REQUIRE(buckets[0].size() == 1);
    REQUIRE(buckets[1].size() == 1);
    REQUIRE(buckets[2].size() == 1);
    REQUIRE(buckets[3].size() == 1);
    CHECK(buckets[0].front().value == "0.040000");
    CHECK(buckets[1].front().value == "0.050000");
    CHECK(buckets[2].front().value == "0.050000");
    CHECK(buckets[3].front().value == "0.050000");
}

TEST_CASE("read_as_of_all_gives_the_manual_point_the_read_for_one_series_gives", "[repository]") {
    auto lg(make_logger(test_suite));

    database_helper h;
    auto ctx = ores::testing::make_generation_context(h);

    market_series_repository series_repo;
    auto s = generate_synthetic_market_series(ctx);
    series_repo.write(h.context(), s);

    const auto t0 = std::chrono::system_clock::now();
    market_observation_repository obs_repo;
    ores::marketdata::repository::observation_lineage_repository lineage_repo;

    obs_repo.insert(h.context(), make_observation(ctx, s.id, "SPOT-1M", t0, 0.0400));
    auto manual = make_observation(ctx, s.id, "SPOT-1M", t0 + std::chrono::minutes(10), 0.0500);
    obs_repo.insert(h.context(), manual);
    lineage_repo.write(h.context(), make_lineage(ctx, manual, "manual"));
    obs_repo.insert(h.context(),
                    make_observation(ctx, s.id, "SPOT-1M", t0 + std::chrono::minutes(20), 0.0450));

    // Before the manual point is keyed, between it and the later feed write, and after both.
    for (const auto minutes : {5, 15, 30}) {
        const auto instant = t0 + std::chrono::minutes(minutes);
        const auto one = obs_repo.read_as_of(h.context(), s.id, instant);
        std::vector<std::string> from_one, from_all;
        for (const auto& o : one)
            from_one.push_back(o.oresmd_uri + " " + o.value);
        for (const auto& o : obs_repo.read_as_of_all(h.context(), instant))
            if (o.series_id == s.id)
                from_all.push_back(o.oresmd_uri + " " + o.value);
        std::ranges::sort(from_one);
        std::ranges::sort(from_all);
        CAPTURE(minutes);
        CHECK(from_all == from_one);
    }
}

TEST_CASE("two_manual_points_on_one_coordinate_read_as_the_newer_one", "[repository]") {
    auto lg(make_logger(test_suite));

    database_helper h;
    auto ctx = ores::testing::make_generation_context(h);

    market_series_repository series_repo;
    auto s = generate_synthetic_market_series(ctx);
    series_repo.write(h.context(), s);

    // The feed writes another coordinate only, so both manual points are keyed on
    // a coordinate no fed value stands at.
    const auto t0 = std::chrono::system_clock::now();
    market_observation_repository obs_repo;
    ores::marketdata::repository::observation_lineage_repository lineage_repo;
    obs_repo.insert(h.context(), make_observation(ctx, s.id, "SPOT-3M", t0, 0.0300));
    // The newer point is keyed first, so a read that kept the store's own order
    // would end on the older one.
    for (const auto& [minutes, value] : {std::pair{20, 0.0600}, std::pair{10, 0.0500}}) {
        auto manual =
            make_observation(ctx, s.id, "SPOT-1M", t0 + std::chrono::minutes(minutes), value);
        obs_repo.insert(h.context(), manual);
        lineage_repo.write(h.context(), make_lineage(ctx, manual, "manual"));
    }

    const auto instant = t0 + std::chrono::minutes(30);
    const auto keyed = datum_uri("SPOT-1M");
    std::vector<std::string> from_one, from_all;
    for (const auto& o : obs_repo.read_as_of(h.context(), s.id, instant))
        if (o.oresmd_uri == keyed)
            from_one.push_back(o.value);
    for (const auto& o : obs_repo.read_as_of_all(h.context(), instant))
        if (o.series_id == s.id && o.oresmd_uri == keyed)
            from_all.push_back(o.value);

    REQUIRE(from_one.size() == 1);
    CHECK(from_one.front() == "0.060000");
    CHECK(from_all == from_one);
}

namespace {

// The session an operator writes a manual point with: the series' party, so
// the party-scoped annex row is visible, and the test database user as the
// actor the annex's modified_by must name.
ores::database::context operator_context(database_helper& h, const boost::uuids::uuid& party_id) {
    return h.context().with_party(h.tenant_id(), party_id, {party_id}, h.db_user());
}

}

TEST_CASE("write_manual_point_is_readable_and_reports_manual", "[repository]") {
    auto lg(make_logger(test_suite));

    database_helper h;
    auto ctx = ores::testing::make_generation_context(h);

    market_series_repository series_repo;
    auto s = generate_synthetic_market_series(ctx);
    series_repo.write(h.context(), s);

    const auto t0 = std::chrono::system_clock::now();
    const auto uri = datum_uri("SPOT-1M");

    market_observation_repository obs_repo;

    // The fed point the operator over-keys, at the same coordinate and instant.
    auto fed = make_observation(ctx, s.id, "SPOT-1M", t0, 0.0400);
    fed.party_id = s.party_id;
    obs_repo.insert(h.context(), fed);

    obs_repo.write_manual_point(operator_context(h, s.party_id),
                                s.id,
                                uri,
                                t0,
                                "0.050000",
                                "system.test",
                                "operator over-key");

    const auto snapshot = obs_repo.read_as_of(h.context(), s.id, t0 + std::chrono::minutes(1));
    REQUIRE(snapshot.size() == 1);
    CHECK(snapshot.front().value == "0.050000");
    CHECK(snapshot.front().oresmd_uri == uri);

    // The annex is what reports the kind, and it names who keyed the point and why.
    ores::marketdata::repository::observation_lineage_repository lineage_repo;
    const auto read = lineage_repo.read_latest_by_observation(h.context(), s.id, t0, uri);
    REQUIRE(read.has_value());
    CHECK(read->point_source_kind == "manual");
    CHECK(read->modified_by == h.db_user());
    CHECK(read->change_reason_code == "system.test");
    CHECK(read->change_commentary == "operator over-key");
    CHECK_FALSE(read->derivation_config_id.has_value());
    CHECK_FALSE(read->source_as_of.has_value());
    CHECK(read->source_series_ids == "[]");
}

TEST_CASE("clear_manual_point_restores_the_fed_value", "[repository]") {
    auto lg(make_logger(test_suite));

    database_helper h;
    auto ctx = ores::testing::make_generation_context(h);

    market_series_repository series_repo;
    auto s = generate_synthetic_market_series(ctx);
    series_repo.write(h.context(), s);

    const auto t0 = std::chrono::system_clock::now();
    const auto keyed_at = t0 + std::chrono::minutes(10);
    const auto feed_after = t0 + std::chrono::minutes(20);
    const auto uri = datum_uri("SPOT-1M");

    market_observation_repository obs_repo;
    auto fed = make_observation(ctx, s.id, "SPOT-1M", t0, 0.0400);
    fed.party_id = s.party_id;
    obs_repo.insert(h.context(), fed);

    obs_repo.write_manual_point(operator_context(h, s.party_id),
                                s.id,
                                uri,
                                keyed_at,
                                "0.050000",
                                "system.test",
                                "operator over-key");
    // The automatic write the manual point must still own the coordinate over.
    auto later = make_observation(ctx, s.id, "SPOT-1M", feed_after, 0.0450);
    later.party_id = s.party_id;
    obs_repo.insert(h.context(), later);

    const auto as_of = t0 + std::chrono::minutes(30);
    const auto before = obs_repo.read_as_of(h.context(), s.id, as_of);
    REQUIRE(before.size() == 1);
    CHECK(before.front().value == "0.050000");

    obs_repo.clear_manual_point(operator_context(h, s.party_id), s.id, uri, keyed_at);

    const auto after = obs_repo.read_as_of(h.context(), s.id, as_of);
    REQUIRE(after.size() == 1);
    CHECK(after.front().value == "0.045000");
    // The same read before and after clearing differs: this is the assertion
    // that fails when clear_manual_point does nothing.
    CHECK(after.front().value != before.front().value);
}

TEST_CASE("clear_manual_point_keeps_the_manual_row_in_history", "[repository]") {
    auto lg(make_logger(test_suite));

    database_helper h;
    auto ctx = ores::testing::make_generation_context(h);

    market_series_repository series_repo;
    auto s = generate_synthetic_market_series(ctx);
    series_repo.write(h.context(), s);

    const auto t0 = std::chrono::system_clock::now();
    const auto uri = datum_uri("SPOT-1M");

    market_observation_repository obs_repo;
    auto fed = make_observation(ctx, s.id, "SPOT-1M", t0, 0.0400);
    fed.party_id = s.party_id;
    obs_repo.insert(h.context(), fed);

    obs_repo.write_manual_point(operator_context(h, s.party_id),
                                s.id,
                                uri,
                                t0,
                                "0.050000",
                                "system.test",
                                "operator over-key");

    ores::marketdata::repository::observation_lineage_repository lineage_repo;
    const auto manual = lineage_repo.read_latest_by_observation(h.context(), s.id, t0, uri);
    REQUIRE(manual.has_value());
    REQUIRE(manual->point_source_kind == "manual");
    const auto manual_id = boost::uuids::to_string(manual->id);

    obs_repo.clear_manual_point(operator_context(h, s.party_id), s.id, uri, t0);

    // No current manual row remains: the coordinate is back to the feed.
    CHECK_FALSE(lineage_repo.read_latest_by_observation(h.context(), s.id, t0, uri).has_value());

    // The row itself is closed, not deleted, so the history still holds it.
    const auto history = lineage_repo.read_all(h.context(), manual_id);
    REQUIRE_FALSE(history.empty());
    CHECK(history.front().point_source_kind == "manual");
    CHECK(history.front().change_commentary == "operator over-key");
}

TEST_CASE("write_manual_point_leaves_neither_row_when_the_annex_write_fails", "[repository]") {
    auto lg(make_logger(test_suite));

    database_helper h;
    auto ctx = ores::testing::make_generation_context(h);

    market_series_repository series_repo;
    auto s = generate_synthetic_market_series(ctx);
    series_repo.write(h.context(), s);

    const auto t0 = std::chrono::system_clock::now();
    const auto uri = datum_uri("SPOT-1M");

    market_observation_repository obs_repo;
    auto fed = make_observation(ctx, s.id, "SPOT-1M", t0, 0.0400);
    fed.party_id = s.party_id;
    obs_repo.insert(h.context(), fed);

    // The annex write is refused by the store (the reason code does not exist),
    // after the observation row has been written in the same transaction. The
    // rollback must undo the observation, so the fed value is untouched.
    CHECK_THROWS(obs_repo.write_manual_point(operator_context(h, s.party_id),
                                             s.id,
                                             uri,
                                             t0,
                                             "0.050000",
                                             "no.such.reason",
                                             "refused annex write"));

    const auto snapshot = obs_repo.read_as_of(h.context(), s.id, t0 + std::chrono::minutes(1));
    REQUIRE(snapshot.size() == 1);
    CHECK(snapshot.front().value == "0.040000");

    ores::marketdata::repository::observation_lineage_repository lineage_repo;
    CHECK_FALSE(lineage_repo.read_latest_by_observation(h.context(), s.id, t0, uri).has_value());
}

namespace {

// Whether two instants are within two seconds of each other. A record time
// comes back from the database as text and the test only needs to know which
// write it names, not the microseconds. Not "near": windows.h defines near as
// an empty macro.
bool is_close_in_time(std::chrono::system_clock::time_point a,
                      std::chrono::system_clock::time_point b) {
    const auto delta = a > b ? a - b : b - a;
    return delta < std::chrono::seconds(2);
}

}

TEST_CASE("read_as_of_records_carries_the_row_record_time", "[repository]") {
    auto lg(make_logger(test_suite));

    database_helper h;
    auto ctx = ores::testing::make_generation_context(h);

    market_series_repository series_repo;
    auto s = generate_synthetic_market_series(ctx);
    series_repo.write(h.context(), s);

    const auto t0 = std::chrono::system_clock::now();
    market_observation_repository obs_repo;
    obs_repo.insert(h.context(), make_observation(ctx, s.id, "SPOT-1M", t0, 0.0400));
    obs_repo.insert(h.context(), make_observation(ctx, s.id, "SPOT-3M", t0, 0.0410));

    const auto written_at = std::chrono::system_clock::now();
    const auto records =
        obs_repo.read_as_of_records(h.context(), s.id, t0 + std::chrono::minutes(1));
    ORES_LOG_SEV(lg, debug) << "Records: " << records.size();

    REQUIRE(records.size() == 2);
    for (const auto& record : records) {
        CHECK(record.observation.series_id == s.id);
        // The point's own instant is the one it was written at, and its record
        // time is when that write landed -- not the instant the snapshot is
        // read at.
        CHECK(is_close_in_time(record.observation.observation_datetime, t0));
        CHECK(is_close_in_time(record.recorded_at, written_at));
    }
}

TEST_CASE("read_as_of_records_takes_the_record_time_of_the_manual_row", "[repository]") {
    auto lg(make_logger(test_suite));

    database_helper h;
    auto ctx = ores::testing::make_generation_context(h);

    market_series_repository series_repo;
    auto s = generate_synthetic_market_series(ctx);
    series_repo.write(h.context(), s);

    const auto t0 = std::chrono::system_clock::now();
    const auto uri = datum_uri("SPOT-1M");

    market_observation_repository obs_repo;
    auto fed = make_observation(ctx, s.id, "SPOT-1M", t0, 0.0400);
    fed.party_id = s.party_id;
    obs_repo.insert(h.context(), fed);

    const auto before_manual = std::chrono::system_clock::now();
    obs_repo.write_manual_point(operator_context(h, s.party_id),
                                s.id,
                                uri,
                                t0,
                                "0.050000",
                                "system.test",
                                "operator over-key");
    const auto after_manual = std::chrono::system_clock::now();

    const auto records =
        obs_repo.read_as_of_records(h.context(), s.id, t0 + std::chrono::minutes(1));
    REQUIRE(records.size() == 1);

    // The manual point owns the coordinate, and its record time is the manual
    // write's, not the fed value's: a reader must not be told the manual value
    // arrived when the feed wrote the value it replaced.
    CHECK(records.front().observation.value == "0.050000");
    CHECK(records.front().recorded_at >= before_manual - std::chrono::seconds(2));
    CHECK(records.front().recorded_at <= after_manual + std::chrono::seconds(2));
}

TEST_CASE("read_as_of_is_the_observations_of_read_as_of_records", "[repository]") {
    auto lg(make_logger(test_suite));

    database_helper h;
    auto ctx = ores::testing::make_generation_context(h);

    market_series_repository series_repo;
    auto s = generate_synthetic_market_series(ctx);
    series_repo.write(h.context(), s);

    const auto t0 = std::chrono::system_clock::now();
    market_observation_repository obs_repo;
    obs_repo.insert(h.context(), make_observation(ctx, s.id, "SPOT-1M", t0, 0.0400));
    obs_repo.insert(h.context(), make_observation(ctx, s.id, "SPOT-3M", t0, 0.0410));

    const auto as_of = t0 + std::chrono::minutes(1);
    const auto records = obs_repo.read_as_of_records(h.context(), s.id, as_of);
    const auto observations = obs_repo.read_as_of(h.context(), s.id, as_of);

    REQUIRE(observations.size() == records.size());
    for (std::size_t i = 0; i < records.size(); ++i) {
        CHECK(observations[i].oresmd_uri == records[i].observation.oresmd_uri);
        CHECK(observations[i].value == records[i].observation.value);
        CHECK(observations[i].observation_datetime == records[i].observation.observation_datetime);
    }
}

TEST_CASE("read_latest_by_series_id_takes_an_observed_since_filter", "[repository]") {
    auto lg(make_logger(test_suite));

    database_helper h;
    auto ctx = ores::testing::make_generation_context(h);

    market_series_repository series_repo;
    auto s = generate_synthetic_market_series(ctx);
    series_repo.write(h.context(), s);

    // Three observations an hour apart, so a bound half an hour past the first
    // drops that one and keeps the other two, whichever way the rows are ordered.
    const auto t0 = std::chrono::system_clock::now();
    market_observation_repository obs_repo;
    for (int i = 0; i < 3; ++i) {
        const auto at = t0 + std::chrono::hours(i);
        const auto maturity = "SINCE-" + std::to_string(i) + "M";
        obs_repo.insert(h.context(), make_observation(ctx, s.id, maturity, at, 1.0 + i));
    }

    const auto sid = boost::uuids::to_string(s.id);
    market_observations_filter filter;
    filter.observation_datetime_from =
        ores::platform::time::datetime::to_iso8601_utc(t0 + std::chrono::minutes(30));

    const auto read = obs_repo.read_latest_by_series_id(h.context(), sid, 0, 500, {}, filter);
    ORES_LOG_SEV(lg, debug) << "Observations since the bound: " << read;

    // The values the read keeps, in no particular order: the two rows at or
    // after the bound, and not the one before it.
    std::vector<std::string> kept;
    for (const auto& observation : read)
        kept.push_back(observation.value);
    std::ranges::sort(kept);
    CHECK(kept == std::vector<std::string>{"2.000000", "3.000000"});
    CHECK(obs_repo.get_total_market_observation_count_by_series_id(h.context(), sid, filter) == 2);
}

TEST_CASE("read_latest_by_series_id_refuses_a_bound_it_cannot_read", "[repository]") {
    auto lg(make_logger(test_suite));

    database_helper h;
    auto ctx = ores::testing::make_generation_context(h);

    market_series_repository series_repo;
    auto s = generate_synthetic_market_series(ctx);
    series_repo.write(h.context(), s);

    market_observations_filter filter;
    filter.observation_datetime_from = "yesterday";

    market_observation_repository obs_repo;
    const auto sid = boost::uuids::to_string(s.id);
    CHECK_THROWS_AS(obs_repo.read_latest_by_series_id(h.context(), sid, 0, 500, {}, filter),
                    std::invalid_argument);
}

TEST_CASE("a_batch_create_over_a_row_past_the_first_read_chunk_is_refused_and_writes_nothing",
          "[repository]") {
    auto lg(make_logger(test_suite));

    database_helper h;
    auto ctx = ores::testing::make_generation_context(h);

    market_series_repository series_repo;
    auto s = generate_synthetic_market_series(ctx);
    series_repo.write(h.context(), s);

    market_observation_repository obs_repo;
    auto observations = generate_synthetic_market_observations(1001, ctx);
    for (auto& o : observations)
        o.series_id = s.id;
    obs_repo.insert(h.context(), observations.back());

    const std::vector<ores::utility::domain::precondition> creates(
        observations.size(),
        {ores::utility::domain::precondition_kind::must_not_exist, std::nullopt});
    ORES_LOG_SEV(lg, info) << "Creating " << observations.size()
                           << " market observations, the last of which exists.";
    CHECK_THROWS_AS(obs_repo.write(h.context(), observations, creates), std::invalid_argument);

    std::vector<std::string> ids;
    for (std::size_t i = 0; i + 1 < observations.size(); ++i)
        ids.push_back(boost::uuids::to_string(observations[i].id));
    CHECK(obs_repo.read_latest(h.context(), ids).empty());
}

TEST_CASE("a_batch_read_of_more_than_one_chunk_returns_every_row", "[repository]") {
    auto lg(make_logger(test_suite));

    database_helper h;
    auto ctx = ores::testing::make_generation_context(h);

    market_series_repository series_repo;
    auto s = generate_synthetic_market_series(ctx);
    series_repo.write(h.context(), s);

    market_observation_repository obs_repo;
    auto observations = generate_synthetic_market_observations(1001, ctx);
    for (auto& o : observations)
        o.series_id = s.id;
    obs_repo.insert(h.context(), observations);

    std::vector<std::string> ids;
    for (const auto& o : observations)
        ids.push_back(boost::uuids::to_string(o.id));
    ORES_LOG_SEV(lg, info) << "Reading " << ids.size() << " market observations by id.";
    CHECK(obs_repo.read_latest(h.context(), ids).size() == observations.size());
}
