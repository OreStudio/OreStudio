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
#include "ores.marketdata.core/repository/build_message_repository.hpp"
#include "ores.marketdata.service/app/build_message_recorder.hpp"
#include "ores.marketdata.service/app/derived_market_object_kind.hpp"
#include "ores.testing/scoped_database_helper.hpp"
#include <boost/uuid/random_generator.hpp>
#include <algorithm>
#include <catch2/catch_test_macros.hpp>
#include <chrono>
#include <string>

constexpr const char* build_message_tags = "[build_messages]";

using namespace ores::marketdata::service::app;

namespace {

build_attempt refused_ladder(const boost::uuids::uuid& party, std::string pair) {
    return {.kind = derived_kind::fx_forward,
            .party_id = party,
            .subject_key = std::move(pair),
            .as_of = std::chrono::sys_days{std::chrono::year{2026} / 12 / 7},
            .severity = build_severity_error,
            .step = build_step_raise,
            .code = build_code_refused,
            .text = "No curve of TRY is published at or before the as-of."};
}

}

TEST_CASE("an attempt is recorded as the object the read of produced objects names",
          build_message_tags) {
    const auto party = boost::uuids::random_generator{}();
    const auto at = std::chrono::system_clock::time_point{std::chrono::seconds{1'800'000'000}};

    const auto row = build_message_of(refused_ladder(party, "EUR/TRY"), at, "the.account");

    REQUIRE(row);
    CHECK(row->party_id == party);
    CHECK(row->kind_code == "fx_forward");
    CHECK(row->subject_key == "EUR/TRY");
    CHECK(row->built_at == at);
    CHECK(row->severity_code == "error");
    CHECK(row->step_code == "raise");
    CHECK(row->code == "refused");
    CHECK(row->message == "No curve of TRY is published at or before the as-of.");
    CHECK(row->modified_by == "the.account");
}

TEST_CASE("an attempt that names no party or no subject is not a row", build_message_tags) {
    const auto party = boost::uuids::random_generator{}();

    CHECK_FALSE(build_message_of(refused_ladder({}, "EUR/TRY"), {}, "the.account"));
    CHECK_FALSE(build_message_of(refused_ladder(party, ""), {}, "the.account"));
}

TEST_CASE("a recorded attempt is read back from the store", build_message_tags) {
    ores::testing::scoped_database_helper h;
    const auto ctx = h.context();
    const auto party = boost::uuids::random_generator{}();

    record_build_attempt(ctx, refused_ladder(party, "EUR/TRY"));

    const auto rows = ores::marketdata::repository::build_message_repository{}.read_latest(ctx);
    const auto mine = std::ranges::count_if(rows, [&](const auto& row) {
        return row.party_id == party && row.subject_key == "EUR/TRY" && row.code == "refused";
    });
    CHECK(mine == 1);
}
