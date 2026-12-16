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
#include "ores.platform/time/datetime.hpp"
#include "ores.reporting.core/service/cut_state.hpp"
#include "ores.reporting.core/service/cut_take_plan.hpp"
#include "test_suite.hpp"
#include <boost/uuid/random_generator.hpp>
#include <catch2/catch_test_macros.hpp>
#include <chrono>
#include <string>
#include <vector>

// The decision these pin: a retake copies its source's data body and replaces
// only the engine, names the source it copies, never stands in the source's
// place, and is never reached by a selection. Nothing here needs a store.

using namespace ores::reporting;
using namespace ores::reporting::service;

namespace {

std::chrono::system_clock::time_point retake_instant(const std::string& text) {
    return ores::platform::time::datetime::from_iso8601_utc(text);
}

domain::cut source_cut_for_retake() {
    boost::uuids::random_generator rg;
    domain::cut cut;
    cut.id = rg();
    cut.party_id = rg();
    cut.kind_code = "EOD";
    cut.scope_code = "ACME-LONDON";
    cut.business_centre_code = "LDN";
    cut.timepoint = retake_instant("2026-10-06T17:00:00Z");
    cut.timepoint_timezone = "Europe/London";
    cut.take_ordinal = 1;
    cut.market_data_snapshot_id = rg();
    cut.deal_population_id = rg();
    cut.reference_data_version = "refdata-41";
    cut.engine_version = "1.8.17.0";
    cut.code_version = "code-9";
    cut.requires_authorisation = true;
    cut.output_is_indicative = false;
    cut.retention_months = 84;
    cut.retention_destination_code = "cold";
    cut.taken_by = "a.reyes";
    cut.taken_at = retake_instant("2026-10-06T17:04:00Z");
    return cut;
}

domain::cut retake_of(const domain::cut& source, const std::string& engine) {
    boost::uuids::random_generator rg;
    return plan_retake(
        source, engine, rg(), 2, "composite run c", retake_instant("2026-10-07T09:00:00Z"));
}

}

TEST_CASE("a retake copies its source's data body and replaces only the engine",
          "[service][cut][retake]") {
    const auto source = source_cut_for_retake();
    const auto retake = retake_of(source, "1.8.18.0");

    CHECK(retake.id != source.id);
    CHECK(retake.kind_code == source.kind_code);
    CHECK(retake.scope_code == source.scope_code);
    CHECK(retake.business_centre_code == source.business_centre_code);
    CHECK(retake.party_id == source.party_id);
    CHECK(retake.timepoint == source.timepoint);
    CHECK(retake.market_data_snapshot_id == source.market_data_snapshot_id);
    CHECK(retake.deal_population_id == source.deal_population_id);
    CHECK(retake.reference_data_version == source.reference_data_version);
    CHECK(retake.code_version == source.code_version);
    CHECK(retake.engine_version == std::optional<std::string>("1.8.18.0"));
    CHECK(retake.retaken_from_cut_id == source.id);
    CHECK(retake.take_ordinal == 2);
}

TEST_CASE("a retake is indicative and waits on no authorisation", "[service][cut][retake]") {
    const auto retake = retake_of(source_cut_for_retake(), "1.8.18.0");
    CHECK(retake.output_is_indicative);
    CHECK_FALSE(retake.requires_authorisation);
}

TEST_CASE("a retake of a later occasion never stands in the place of an earlier cut",
          "[service][cut][retake]") {
    const auto earlier = source_cut_for_retake();
    auto later = earlier;
    later.id = boost::uuids::random_generator()();
    later.timepoint = retake_instant("2026-10-07T17:00:00Z");
    const auto retake = retake_of(later, "1.8.18.0");

    auto same_body_no_source = retake;
    same_body_no_source.retaken_from_cut_id.reset();
    CHECK(stands_in_the_place_of(same_body_no_source, earlier));
    CHECK_FALSE(stands_in_the_place_of(retake, earlier));
}

TEST_CASE("a selection never reaches a retake", "[service][cut][retake]") {
    const auto source = source_cut_for_retake();
    const auto kept = without_retakes({source, retake_of(source, "1.8.18.0")});
    REQUIRE(kept.size() == 1);
    CHECK(kept.front().id == source.id);
}

TEST_CASE("a second member on one engine finds the retake the first one took",
          "[service][cut][retake]") {
    const auto source = source_cut_for_retake();
    const auto retake = retake_of(source, "1.8.18.0");
    const std::vector<domain::cut> occasion{source, retake};

    const auto found = find_retake(occasion, source, "1.8.18.0");
    REQUIRE(found);
    CHECK(found->id == retake.id);
    CHECK_FALSE(find_retake(occasion, source, "1.8.19.0"));
    CHECK_FALSE(find_retake(occasion, retake, "1.8.18.0"));
}
