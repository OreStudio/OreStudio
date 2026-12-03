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
#include "ores.iam.api/generators/account_generator.hpp"
#include "ores.iam.core/repository/account_repository.hpp"
#include "ores.inbox.core/service/approval_lifecycle.hpp"
#include "ores.marketdata.core/repository/fx_vol_surface_publish_repository.hpp"
#include "ores.marketdata.service/app/set_withdrawal.hpp"
#include "ores.testing/make_generation_context.hpp"
#include "published_surface_fixture.hpp"
#include <boost/uuid/uuid_io.hpp>
#include <catch2/catch_test_macros.hpp>

using ores::inbox::service::approval_lifecycle;
using ores::marketdata::service::app::set_kind;
using ores::marketdata::service::app::withdraw_set;
using ores::marketdata::service::tests::surface_fixture;

namespace {

constexpr const char* set_withdrawal_tags = "[set_withdrawal]";

/// The kind code a withdrawal of the fixture's set is raised under.
constexpr const char* withdrawal_kind = "marketdata.fx_vol_surface_withdrawal";

/**
 * @brief A second person of the tenant, who answers the requests a test raises.
 *
 * The database refuses a decision by the person who asked, so every approved
 * request needs an account that is not the fixture's actor.
 */
boost::uuids::uuid seed_decider(ores::testing::scoped_database_helper& h) {
    auto gctx = ores::testing::make_generation_context(h);
    auto a = ores::iam::generators::generate_synthetic_account(gctx);
    a.account_type = "service";
    a.change_reason_code = "system.test";
    ores::iam::repository::account_repository{}.write(h.context(), a);
    return a.id;
}

/// A withdrawal request of the fixture's set, waiting on a decider.
boost::uuids::uuid raise_withdrawal_request(surface_fixture& f, const std::string& why = "") {
    approval_lifecycle lifecycle(*f.party);
    const auto kind = lifecycle.kind(withdrawal_kind);
    REQUIRE(kind.has_value());
    const auto me = lifecycle.actor_account_id();
    REQUIRE(me.has_value());
    const auto raised =
        lifecycle.raise(*kind, why.empty() ? "The fixture takes its surface out of use" : why, *me);
    return raised.id;
}

/// A withdrawal request the decider has approved, which is what the act needs.
boost::uuids::uuid approved_withdrawal_request(surface_fixture& f,
                                               const boost::uuids::uuid& decider) {
    approval_lifecycle lifecycle(*f.party);
    const auto kind = lifecycle.kind(withdrawal_kind);
    REQUIRE(kind.has_value());
    const auto me = lifecycle.actor_account_id();
    REQUIRE(me.has_value());
    const auto raised = lifecycle.raise(*kind, "The 3M smile was stale", *me);
    const auto decided = lifecycle.decide(
        boost::uuids::to_string(raised.id), raised.version, "approve", decider, "");
    REQUIRE(decided.state_code == "approved");
    return raised.id;
}

std::string text_of(const boost::uuids::uuid& id) {
    return boost::uuids::to_string(id);
}

}

TEST_CASE("a_withdrawal_states_the_account_the_reason_and_the_request", set_withdrawal_tags) {
    surface_fixture f(std::chrono::system_clock::now() - std::chrono::minutes{1});
    const auto request = approved_withdrawal_request(f, seed_decider(f.h));

    const auto answer = withdraw_set(*f.party,
                                     set_kind::surface,
                                     f.publish_id(),
                                     "common.stale_data",
                                     "The 3M smile was stale.",
                                     text_of(request));

    REQUIRE(answer.success);
    CHECK_FALSE(answer.withdrawn_by.empty());
    CHECK_FALSE(answer.withdrawn_at.empty());

    // The record keeps its publisher and states beside it that it left use.
    ores::marketdata::repository::fx_vol_surface_publish_repository repo;
    const auto stored = repo.read_latest(*f.party, f.publish_id());
    REQUIRE(stored.size() == 1);
    CHECK(stored.front().change_reason_code == "system.surface_withdrawn");
    // The reason code says the set left use and never why, so the reason the
    // person chose opens the commentary and the request closes it.
    CHECK(stored.front().change_commentary ==
          "Withdrawn as common.stale_data: The 3M smile was stale. (request " + text_of(request) +
              ")");
    CHECK(stored.front().modified_by == answer.withdrawn_by);
    CHECK(stored.front().published_by.empty() == false);
}

TEST_CASE("a_surface_already_withdrawn_is_refused_and_says_so", set_withdrawal_tags) {
    surface_fixture f(std::chrono::system_clock::now() - std::chrono::minutes{1});
    const auto decider = seed_decider(f.h);
    const auto first = withdraw_set(*f.party,
                                    set_kind::surface,
                                    f.publish_id(),
                                    "common.stale_data",
                                    "",
                                    text_of(approved_withdrawal_request(f, decider)));
    REQUIRE(first.success);

    const auto again = withdraw_set(*f.party,
                                    set_kind::surface,
                                    f.publish_id(),
                                    "common.stale_data",
                                    "",
                                    text_of(approved_withdrawal_request(f, decider)));

    CHECK_FALSE(again.success);
    // The refusal names the account and the instant that ended the set, so a
    // person reads who took it out of use rather than a bare refusal.
    CHECK(again.message.find("withdrawn") != std::string::npos);
    CHECK(again.message.find(first.withdrawn_by) != std::string::npos);
    CHECK(again.message.find("withdrawn at") != std::string::npos);
}

TEST_CASE("a_withdrawal_that_names_no_reason_is_refused", set_withdrawal_tags) {
    surface_fixture f(std::chrono::system_clock::now() - std::chrono::minutes{1});
    const auto request = approved_withdrawal_request(f, seed_decider(f.h));

    const auto answer =
        withdraw_set(*f.party, set_kind::surface, f.publish_id(), "", "", text_of(request));

    CHECK_FALSE(answer.success);
    CHECK(answer.message.find("why") != std::string::npos);
}

TEST_CASE("a_set_that_does_not_exist_is_refused_in_words", set_withdrawal_tags) {
    surface_fixture f(std::chrono::system_clock::now() - std::chrono::minutes{1});
    const auto request = approved_withdrawal_request(f, seed_decider(f.h));

    const auto answer = withdraw_set(*f.party,
                                     set_kind::surface,
                                     "00000000-0000-4000-8000-000000000001",
                                     "common.stale_data",
                                     "",
                                     text_of(request));

    CHECK_FALSE(answer.success);
    CHECK(answer.message.find("No published surface") != std::string::npos);
}

TEST_CASE("a_kind_names_the_withdrawal_request_it_is_raised_under", set_withdrawal_tags) {
    using ores::marketdata::service::app::set_kind_of;
    using ores::marketdata::service::app::withdrawal_kind_of;

    REQUIRE(set_kind_of("surface").has_value());
    CHECK(*set_kind_of("surface") == set_kind::surface);
    REQUIRE(set_kind_of("forward").has_value());
    CHECK(*set_kind_of("forward") == set_kind::forward);
    CHECK_FALSE(set_kind_of("curve").has_value());
    CHECK_FALSE(set_kind_of("").has_value());

    CHECK(withdrawal_kind_of(set_kind::surface) == "marketdata.fx_vol_surface_withdrawal");
    CHECK(withdrawal_kind_of(set_kind::forward) == "marketdata.fx_forward_withdrawal");
}

TEST_CASE("a_withdrawal_request_that_nobody_approved_authorises_nothing", set_withdrawal_tags) {
    surface_fixture f(std::chrono::system_clock::now() - std::chrono::minutes{1});
    const auto request = text_of(raise_withdrawal_request(f));

    const auto waiting =
        withdraw_set(*f.party, set_kind::surface, f.publish_id(), "common.stale_data", "", request);

    CHECK_FALSE(waiting.success);
    CHECK(waiting.message.find("waiting") != std::string::npos);

    // The set is untouched by a refused act.
    ores::marketdata::repository::fx_vol_surface_publish_repository repo;
    const auto stored = repo.read_latest(*f.party, f.publish_id());
    REQUIRE(stored.size() == 1);
    CHECK(stored.front().change_reason_code != "system.surface_withdrawn");
}

TEST_CASE("a_publish_request_does_not_authorise_a_withdrawal", set_withdrawal_tags) {
    surface_fixture f(std::chrono::system_clock::now() - std::chrono::minutes{1});

    // The request the fixture published under is a request of the publish kind,
    // and a publish is not the act that ends a set.
    const auto refused = withdraw_set(
        *f.party, set_kind::surface, f.publish_id(), "common.stale_data", "", f.request_id());

    CHECK_FALSE(refused.success);
    CHECK(refused.message.find("marketdata.fx_vol_surface_publish") != std::string::npos);
    CHECK(refused.message.find(withdrawal_kind) != std::string::npos);
}

TEST_CASE("one_decision_authorises_one_withdrawal", set_withdrawal_tags) {
    surface_fixture f(std::chrono::system_clock::now() - std::chrono::minutes{1});
    const auto request = approved_withdrawal_request(f, seed_decider(f.h));

    const auto first = withdraw_set(
        *f.party, set_kind::surface, f.publish_id(), "common.stale_data", "", text_of(request));
    REQUIRE(first.success);

    // The same request cannot end a set a second time.
    const auto again = withdraw_set(
        *f.party, set_kind::surface, f.publish_id(), "common.stale_data", "", text_of(request));
    CHECK_FALSE(again.success);
    CHECK(again.message.find("already ended") != std::string::npos);
}

TEST_CASE("a_superseded_surface_may_be_withdrawn", set_withdrawal_tags) {
    surface_fixture f(std::chrono::system_clock::now() - std::chrono::minutes{1});

    // A later publish replaced the fixture's set, so the as-ofs after it read
    // the successor. The as-ofs before it still read this one, which is why a
    // set that was wrong has to be able to leave use after it was replaced.
    ores::marketdata::repository::fx_vol_surface_publish_repository repo;
    auto record = repo.read_latest(*f.party, f.publish_id()).front();
    record.superseded_at = f.published_at() + std::chrono::hours{1};
    record.superseded_by_request_id = boost::uuids::random_generator{}();
    record.superseded_as_of = f.published_at() + std::chrono::hours{1};
    repo.write(*f.party,
               record,
               {ores::utility::domain::precondition_kind::must_match_version,
                static_cast<std::uint32_t>(record.version)});

    const auto answer = withdraw_set(*f.party,
                                     set_kind::surface,
                                     f.publish_id(),
                                     "common.stale_data",
                                     "The set was wrong when it was built.",
                                     text_of(approved_withdrawal_request(f, seed_decider(f.h))));

    CHECK(answer.success);

    const auto stored = repo.read_latest(*f.party, f.publish_id());
    REQUIRE(stored.size() == 1);
    CHECK(stored.front().change_reason_code == "system.surface_withdrawn");
    // The end it already had is kept: a set is superseded and withdrawn, and
    // the two facts answer different questions.
    CHECK(stored.front().superseded_at.has_value());
}
