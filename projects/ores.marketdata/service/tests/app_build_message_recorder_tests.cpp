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
#include "ores.refdata.core/repository/fx_forward_blueprint_repository.hpp"
#include "ores.testing/scoped_database_helper.hpp"
#include <boost/uuid/random_generator.hpp>
#include <boost/uuid/uuid_io.hpp>
#include <boost/algorithm/string/case_conv.hpp>
#include <algorithm>
#include <catch2/catch_test_macros.hpp>
#include <chrono>
#include <stdexcept>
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

/// Gives a party the forward blueprint of a pair, which makes the pair a subject of the party.
void hold_forward_blueprint(ores::testing::scoped_database_helper& h,
                            const boost::uuids::uuid& party,
                            const std::string& base,
                            const std::string& quote) {
    ores::refdata::domain::fx_forward_blueprint blueprint;
    blueprint.tenant_id = h.tenant_id();
    blueprint.id = boost::uuids::random_generator{}();
    blueprint.party_id = party;
    blueprint.base_currency_code = base;
    blueprint.quote_currency_code = quote;
    blueprint.name = base + quote + "_CIP";
    blueprint.method = "covered_interest_parity";
    blueprint.modified_by = h.db_user();
    blueprint.performed_by = h.db_user();
    blueprint.change_reason_code = "system.test";
    blueprint.change_commentary = "A forward blueprint for a test";
    ores::refdata::repository::fx_forward_blueprint_repository{}.write(h.context(), blueprint);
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
    hold_forward_blueprint(h, party, "EUR", "TRY");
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

TEST_CASE("a pair the party holds no forward blueprint of is not read as an object",
          build_message_tags) {
    ores::testing::scoped_database_helper h;
    const auto ctx = h.context();
    const auto party = boost::uuids::random_generator{}();
    hold_forward_blueprint(h, boost::uuids::random_generator{}(), "EUR", "TRY");
    record_build_attempt(ctx, refused_ladder(party, "EUR/TRY"));

    ores::marketdata::messaging::list_produced_objects_request request;
    request.party_id = boost::uuids::to_string(party);
    const std::vector<derived_kind> kinds{derived_kind::fx_forward};
    const auto answer = list_produced_objects(ctx, request, kinds);

    CHECK(answer.objects.empty());
    CHECK(answer.lacks.empty());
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

TEST_CASE("a reference to data is stored as its kind and its key", build_message_tags) {
    const data_ref spot{.kind = "fx_spot", .key = "EUR/TRY"};

    CHECK(to_stored(spot) == "fx_spot:EUR/TRY");
    CHECK(data_ref_of("fx_spot:EUR/TRY") == spot);
    CHECK(to_stored({}).empty());
    CHECK(to_stored({.kind = "curve", .key = ""}).empty());
    CHECK(data_ref_of("") == data_ref{});
    CHECK(data_ref_of("no colon") == data_ref{});
    CHECK(data_ref_of("curve:") == data_ref{});
}

TEST_CASE("a refusal that names its data is recorded with the reference", build_message_tags) {
    const auto party = boost::uuids::random_generator{}();
    const build_refusal named("No spot of EUR/TRY was observed.",
                              {.kind = "fx_spot", .key = "EUR/TRY"});
    const std::runtime_error plain("The store did not answer.");

    auto attempt = refused_ladder(party, "EUR/TRY");
    attempt.about = about_of(named);
    const auto row = build_message_of(attempt, "the.account");

    REQUIRE(row);
    CHECK(row->about == "fx_spot:EUR/TRY");
    CHECK(about_of(plain) == data_ref{});
    CHECK(build_message_of(refused_ladder(party, "EUR/TRY"), "the.account")->about.empty());
}

TEST_CASE("the read of produced objects states the data a message is about",
          build_message_tags) {
    ores::testing::scoped_database_helper h;
    const auto ctx = h.context();
    const auto party = boost::uuids::random_generator{}();
    hold_forward_blueprint(h, party, "EUR", "TRY");
    hold_forward_blueprint(h, party, "USD", "TRY");
    auto spot = refused_ladder(party, "EUR/TRY");
    spot.about = {.kind = "fx_spot", .key = "EUR/TRY"};
    record_build_attempt(ctx, spot);
    auto curve = refused_ladder(party, "USD/TRY");
    curve.about = {.kind = "curve",
                   .key = boost::uuids::to_string(boost::uuids::random_generator{}())};
    record_build_attempt(ctx, curve);

    ores::marketdata::messaging::list_produced_objects_request request;
    request.party_id = boost::uuids::to_string(party);
    const std::vector<derived_kind> kinds{derived_kind::fx_forward};
    const auto answer = list_produced_objects(ctx, request, kinds);

    // A curve whose configuration the store does not hold has no name to link.
    REQUIRE(answer.objects.size() == 2);
    const auto found = std::ranges::find(
        answer.objects, "USD/TRY", &ores::marketdata::messaging::produced_object::name);
    REQUIRE(found != answer.objects.end());
    const auto& object = *found;
    REQUIRE(object.measures.size() == 1);
    REQUIRE(object.measures.front().messages.size() == 1);
    const auto& of_curve = object.measures.front().messages.front().about;
    CHECK(of_curve.kind == "curve");
    CHECK(of_curve.name.empty());

    // A pair with no spot is a red object, and it is named under the spot it lacks.
    const auto no_spot = std::ranges::find(
        answer.objects, "EUR/TRY", &ores::marketdata::messaging::produced_object::name);
    REQUIRE(no_spot != answer.objects.end());
    CHECK(no_spot->health == "red");
    REQUIRE(answer.lacks.size() == 1);
    const auto& lack = answer.lacks.front();
    CHECK(lack.kind == "fx_spot");
    CHECK(lack.key == "EUR/TRY");
    CHECK(lack.object_kind == "fx_forward");
    CHECK(lack.asset_class == "fx");
    CHECK(lack.party_id == boost::uuids::to_string(party));
    CHECK(lack.objects == std::vector<std::string>{"EUR/TRY"});
}
