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
#include "ores.database/repository/unit_of_work.hpp"
#include "ores.marketdata.core/repository/build_message_repository.hpp"
#include "ores.marketdata.service/app/build_message_recorder.hpp"
#include "ores.marketdata.service/app/derived_market_object_kind.hpp"
#include "ores.marketdata.service/app/produced_object_reader.hpp"
#include "ores.testing/scoped_database_helper.hpp"
#include <boost/uuid/random_generator.hpp>
#include <boost/uuid/uuid_io.hpp>
#include <boost/algorithm/string/case_conv.hpp>
#include <algorithm>
#include <catch2/catch_test_macros.hpp>
#include <chrono>
#include <string>
#include <vector>

constexpr const char* build_message_tags = "[build_messages]";

using namespace ores::marketdata::service::app;

namespace {

build_attempt refused_ladder(const boost::uuids::uuid& party, std::string pair) {
    return {.kind = derived_kind::fx_forward,
            .party_id = party,
            .subject_key = std::move(pair),
            .as_of = std::chrono::sys_days{std::chrono::year{2026} / 12 / 7},
            .outcome = build_outcome::raise_refused,
            .text = "No curve of TRY is published at or before the as-of."};
}

}

TEST_CASE("an attempt is recorded as the object the read of produced objects names",
          build_message_tags) {
    const auto party = boost::uuids::random_generator{}();

    const auto row = build_message_of(refused_ladder(party, "EUR/TRY"), "the.account");

    REQUIRE(row);
    CHECK(row->party_id == party);
    CHECK(row->kind_code == "fx_forward");
    CHECK(row->subject_key == "EUR/TRY");
    CHECK(row->code == "raise_refused");
    CHECK(row->message == "No curve of TRY is published at or before the as-of.");
    CHECK(row->modified_by == "the.account");
}

TEST_CASE("an attempt that names no party or no subject is not a row", build_message_tags) {
    const auto party = boost::uuids::random_generator{}();

    CHECK_FALSE(build_message_of(refused_ladder({}, "EUR/TRY"), "the.account"));
    CHECK_FALSE(build_message_of(refused_ladder(party, ""), "the.account"));
}

TEST_CASE("a subject named by an id is recorded as the read of produced objects answers it",
          build_message_tags) {
    const auto party = boost::uuids::random_generator{}();
    const auto id = boost::uuids::to_string(boost::uuids::random_generator{}());

    const auto row =
        build_message_of(refused_ladder(party, boost::algorithm::to_upper_copy(id)), "the.account");

    REQUIRE(row);
    CHECK(row->subject_key == id);
}

TEST_CASE("each outcome is stored as the step and what the step did", build_message_tags) {
    CHECK(to_code(build_outcome::raise_refused) == "raise_refused");
    CHECK(to_code(build_outcome::apply_refused) == "apply_refused");
    CHECK(to_code(build_outcome::apply_deferred) == "apply_deferred");
}

TEST_CASE("a recorded attempt is read back from the store", build_message_tags) {
    ores::testing::scoped_database_helper h;
    const auto ctx = h.context();
    const auto party = boost::uuids::random_generator{}();

    record_build_attempt(ctx, refused_ladder(party, "EUR/TRY"));

    const auto rows = ores::marketdata::repository::build_message_repository{}.read_latest(ctx);
    const auto mine = std::ranges::count_if(rows, [&](const auto& row) {
        return row.party_id == party && row.subject_key == "EUR/TRY" && row.code == "raise_refused";
    });
    CHECK(mine == 1);
}

TEST_CASE("a message the store refuses does not stop the act it was written in",
          build_message_tags) {
    ores::testing::scoped_database_helper h;
    const auto ctx = h.context();
    const auto party = boost::uuids::random_generator{}();
    auto refused = build_message_of(refused_ladder(party, "EUR/TRY"), "the.account");
    auto taken = build_message_of(refused_ladder(party, "USD/TRY"), "the.account");
    REQUIRE(refused);
    REQUIRE(taken);
    refused->code = "a code the store does not take";
    refused->performed_by = ctx.service_account();
    taken->performed_by = ctx.service_account();

    {
        ores::database::repository::unit_of_work uow(ctx);
        CHECK_FALSE(record_build_message(uow.ctx(), *refused));
        CHECK(record_build_message(uow.ctx(), *taken));
        uow.commit();
    }

    const auto rows = ores::marketdata::repository::build_message_repository{}.read_latest(ctx);
    const auto of = [&](const std::string& pair) {
        return std::ranges::count_if(
            rows, [&](const auto& row) { return row.party_id == party && row.subject_key == pair; });
    };
    CHECK(of("EUR/TRY") == 0);
    CHECK(of("USD/TRY") == 1);
}

TEST_CASE("a subject whose every build was refused is read as an object with no set",
          build_message_tags) {
    ores::testing::scoped_database_helper h;
    const auto ctx = h.context();
    const auto party = boost::uuids::random_generator{}();
    record_build_attempt(ctx, refused_ladder(party, "EUR/TRY"));

    ores::marketdata::messaging::list_produced_objects_request request;
    request.party_id = boost::uuids::to_string(party);
    const std::vector<derived_kind> kinds{derived_kind::curve, derived_kind::fx_forward};
    const auto answer = list_produced_objects(ctx, request, kinds);

    REQUIRE(answer.objects.size() == 1);
    const auto& object = answer.objects.front();
    CHECK(object.kind == "fx_forward");
    CHECK(object.name == "EUR/TRY");
    CHECK(object.publish_id.empty());
    CHECK(object.health == "red");
    REQUIRE(object.measures.size() == 1);
    REQUIRE(object.measures.front().messages.size() == 1);
    CHECK(object.measures.front().messages.front().text ==
          "No curve of TRY is published at or before the as-of.");

    const std::vector<derived_kind> curves{derived_kind::curve};
    CHECK(list_produced_objects(ctx, request, curves).objects.empty());
}

TEST_CASE("a curve whose configuration is gone is not read as an object with no set",
          build_message_tags) {
    ores::testing::scoped_database_helper h;
    const auto ctx = h.context();
    const auto party = boost::uuids::random_generator{}();
    auto attempt =
        refused_ladder(party, boost::uuids::to_string(boost::uuids::random_generator{}()));
    attempt.kind = derived_kind::curve;
    record_build_attempt(ctx, attempt);

    ores::marketdata::messaging::list_produced_objects_request request;
    request.party_id = boost::uuids::to_string(party);
    const std::vector<derived_kind> kinds{derived_kind::curve, derived_kind::fx_forward};

    CHECK(list_produced_objects(ctx, request, kinds).objects.empty());
}
