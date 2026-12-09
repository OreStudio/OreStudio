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
#include "curve_publish_fixture.hpp"
#include "curve_publish_steps.hpp"
#include "ores.iam.api/generators/account_generator.hpp"
#include "ores.iam.core/repository/account_repository.hpp"
#include "ores.inbox.api/domain/approval_kind.hpp"
#include "ores.inbox.core/repository/approval_decision_repository.hpp"
#include "ores.inbox.core/repository/approval_kind_repository.hpp"
#include "ores.inbox.core/service/approval_lifecycle.hpp"
#include "ores.marketdata.api/domain/market_series.hpp"
#include "ores.marketdata.api/messaging/operations_protocol.hpp"
#include "ores.marketdata.core/repository/curve_publish_repository.hpp"
#include "ores.marketdata.core/repository/market_observation_repository.hpp"
#include "ores.marketdata.core/repository/market_series_repository.hpp"
#include "ores.marketdata.core/service/series_snapshot_reader.hpp"
#include "ores.marketdata.service/app/curve_candidate_service.hpp"
#include "ores.marketdata.service/app/curve_republish_service.hpp"
#include "ores.marketdata.service/app/curve_withdrawal.hpp"
#include "ores.marketdata.service/messaging/approval_gated_curve_publish_handler.hpp"
#include "ores.refdata.api/domain/ir_curve_bootstrap_config.hpp"
#include "ores.refdata.api/domain/ir_curve_bootstrap_pillar.hpp"
#include "ores.refdata.api/generators/party_generator.hpp"
#include "ores.refdata.core/repository/ir_curve_bootstrap_config_repository.hpp"
#include "ores.refdata.core/repository/ir_curve_bootstrap_pillar_repository.hpp"
#include "ores.refdata.core/repository/party_repository.hpp"
#include "ores.testing/make_generation_context.hpp"
#include "ores.testing/scoped_database_helper.hpp"
#include "ores.utility/uuid/tenant_id.hpp"
#include <boost/uuid/random_generator.hpp>
#include <boost/uuid/uuid_io.hpp>
#include <algorithm>
#include <catch2/catch_test_macros.hpp>
#include <catch2/matchers/catch_matchers_string.hpp>
#include <chrono>
#include <optional>
#include <stdexcept>
#include <string>
#include <tuple>

constexpr const char* tags = "[curve_publish]";

namespace {

using ores::inbox::service::approval_lifecycle;
using ores::marketdata::service::app::curve_publish_kind_code;
using ores::marketdata::service::tests::publish_subject;
using ores::marketdata::service::tests::raise_publish_request;
using ores::marketdata::service::tests::record_publication;
using ores::marketdata::service::tests::resolve_publish_subject;
using ores::marketdata::service::tests::verdict_on_publish;
using namespace ores::marketdata::service::tests;

}

namespace {

using ores::inbox::service::approval_lifecycle;


}


TEST_CASE("a_zero_rule_a_run_left_open_is_restored_before_the_next_test", tags) {
    ores::testing::scoped_database_helper h;
    const auto ctx = h.context().with_tenant(ores::utility::uuid::tenant_id::system(), h.db_user());
    approval_lifecycle lifecycle(ctx);
    const auto found = lifecycle.kind(std::string(curve_publish_kind_code));
    REQUIRE(found);
    auto leaked = *found;
    leaked.auto_approval_code = "every_request";
    leaked.change_reason_code = "system.test";
    leaked.change_commentary = "Left open by a run that aborted";
    ores::inbox::repository::approval_kind_repository repo;
    repo.write(ctx, leaked);

    {
        zero_approval_kind zeroed(h);
    }

    const auto after = lifecycle.kind(std::string(curve_publish_kind_code));
    REQUIRE(after);
    CHECK(after->auto_approval_code == "system_tenant");
    CHECK(after->change_reason_code == "system.initial_load");
}

TEST_CASE("a_publish_that_names_no_request_is_refused_and_states_the_kind",
          "[curve_publish][approval]") {
    ores::testing::scoped_database_helper h;
    const auto maker = seed_person(h);

    const auto verdict = verdict_on_publish(maker.ctx, "", publish_subject{});

    CHECK_FALSE(verdict.approved);
    CHECK(verdict.state_code.empty());
    CHECK(verdict.message.find(std::string(curve_publish_kind_code)) != std::string::npos);
}

TEST_CASE("a_raise_without_a_subject_is_refused", tags) {
    ores::testing::scoped_database_helper h;
    const auto maker = seed_person(h);

    // No curve named.
    CHECK_THROWS_AS(resolve_publish_subject(maker.ctx, "", as_of), std::invalid_argument);
    // No as-of named.
    CHECK_THROWS_AS(
        resolve_publish_subject(maker.ctx,
                                boost::uuids::to_string(boost::uuids::random_generator{}()),
                                std::chrono::system_clock::time_point{}),
        std::invalid_argument);
    // A curve the store does not hold.
    CHECK_THROWS_AS(
        resolve_publish_subject(
            maker.ctx, boost::uuids::to_string(boost::uuids::random_generator{}()), as_of),
        std::invalid_argument);
}

TEST_CASE("asking_for_a_publish_raises_the_kind_and_records_the_subject", tags) {
    curve_fixture f;
    const auto maker = seed_person(f.h);
    const auto subject = f.subject();

    const auto raised = raise_publish_request(maker.ctx, subject, "The desk prices off this curve");

    CHECK(raised.kind_code == curve_publish_kind_code);
    CHECK(raised.state_code == "waiting");
    CHECK(raised.requested_by == maker.account.id);
    // The kind carries a review window, so a request states when it stops
    // waiting rather than staying in a queue nobody reads.
    CHECK(raised.expires_at.has_value());

    // The subject is the kind's detail, keyed by the request: the curve, the
    // instant and the party the request authorises, and nothing published yet.
    ores::marketdata::repository::curve_publish_repository repo;
    const auto record = repo.read_latest_by_request_and_config(
        maker.ctx, boost::uuids::to_string(raised.id), boost::uuids::to_string(f.config_id));
    REQUIRE(record.has_value());
    CHECK(record->bootstrap_config_id == f.config_id);
    CHECK(record->output_series_id == f.output_series_id);
    CHECK(record->party_id == f.party_id);
    CHECK(record->as_of == as_of);
    CHECK(record->published_by.empty());
    CHECK_FALSE(record->published_at.has_value());

    // The publish waits: the request it names is not approved yet.
    const auto verdict = verdict_on_publish(maker.ctx, boost::uuids::to_string(raised.id), subject);
    CHECK_FALSE(verdict.approved);
    CHECK(verdict.state_code == "waiting");
}

TEST_CASE("the_market_risk_decider_sees_the_request_and_approving_it_permits_the_publish", tags) {
    curve_fixture f;
    const auto maker = seed_person(f.h);
    const auto decider = seed_person(f.h);
    const auto subject = f.subject();

    const auto raised = raise_publish_request(maker.ctx, subject, "Today's bootstrapped curve");
    const auto id = boost::uuids::to_string(raised.id);

    approval_lifecycle deciders_view(decider.ctx);
    const auto queue = deciders_view.queue(
        {.kind_codes = {std::string(curve_publish_kind_code)}}, decider.account.id, 0, 500);
    const auto listed =
        std::ranges::any_of(queue.requests, [&](const auto& r) { return r.id == raised.id; });
    CHECK(listed);

    const auto decided =
        deciders_view.decide(id, raised.version, "approve", decider.account.id, "");
    REQUIRE(decided.outcome == "ok");
    CHECK(decided.state_code == "approved");

    const auto verdict = verdict_on_publish(maker.ctx, id, subject);
    CHECK(verdict.approved);
    CHECK(verdict.state_code == "approved");
    CHECK(verdict.message.empty());
    REQUIRE(verdict.record.has_value());
    CHECK(verdict.record->bootstrap_config_id == f.config_id);
}

TEST_CASE("a_set_that_names_a_curve_twice_is_refused_in_words", tags) {
    curve_fixture f;
    const auto maker = seed_person(f.h);
    const auto subject = f.subject();

    // The store would refuse the repeat at the natural key, in words a caller
    // cannot read, so the set is refused before anything is written.
    try {
        // The raise is discarded on purpose: this set must throw.
        (void)raise_publish_request_set(maker.ctx, {subject, subject}, "A set that repeats itself");
        FAIL("A set that names one curve twice was raised.");
    } catch (const std::invalid_argument& e) {
        const auto message = std::string(e.what());
        CHECK(message.find("twice") != std::string::npos);
        CHECK(message.find(boost::uuids::to_string(f.config_id)) != std::string::npos);
    }
}

TEST_CASE("one_request_authorises_a_set_and_each_member_publishes_once", tags) {
    curve_fixture f;
    const auto maker = seed_person(f.h);
    const auto decider = seed_person(f.h);
    const auto first = f.subject();
    const auto second_config_id = f.seed_second_buildable_curve();
    const auto second =
        resolve_publish_subject(maker.ctx, boost::uuids::to_string(second_config_id), as_of);

    // One raise for the party's two curves, and one decider for the set.
    const auto raised =
        raise_publish_request_set(maker.ctx, {first, second}, "The party's whole curve set");
    const auto id = boost::uuids::to_string(raised.id);
    REQUIRE(raised.state_code == "waiting");

    // The set is readable by the request, which is what a decider is shown.
    ores::marketdata::messaging::curve_publishes_filter by_request;
    by_request.request_id = raised.id;
    const auto members = ores::marketdata::repository::curve_publish_repository{}.read_latest(
        maker.ctx, 0, 10, {}, by_request);
    REQUIRE(members.size() == 2);

    approval_lifecycle deciders_view(decider.ctx);
    const auto decided =
        deciders_view.decide(id, raised.version, "approve", decider.account.id, "");
    REQUIRE(decided.outcome == "ok");

    // One approval permits each member, in its own act.
    const auto verdict_first = verdict_on_publish(maker.ctx, id, first);
    CHECK(verdict_first.approved);
    const auto verdict_second = verdict_on_publish(maker.ctx, id, second);
    CHECK(verdict_second.approved);

    // A curve the request does not name is refused, in words that name the set
    // it does authorise.
    const auto third_config_id = f.seed_second_curve("USD-SOFR-THIRD");
    const auto third =
        resolve_publish_subject(maker.ctx, boost::uuids::to_string(third_config_id), as_of);
    const auto refused = verdict_on_publish(maker.ctx, id, third);
    CHECK_FALSE(refused.approved);
    CHECK(refused.message.find("authorises") != std::string::npos);

    // A member that published is spent, and its neighbour is not.
    record_publication(maker.ctx, *verdict_first.record, "maker");
    const auto spent = verdict_on_publish(maker.ctx, id, first);
    CHECK_FALSE(spent.approved);
    CHECK(spent.message.find("already published") != std::string::npos);
    CHECK(verdict_on_publish(maker.ctx, id, second).approved);
}

TEST_CASE("an_approved_subject_publishes_exactly_that_and_records_the_publisher", tags) {
    curve_fixture f;
    const auto maker = seed_person(f.h);
    const auto decider = seed_person(f.h);
    const auto subject = f.subject();

    const auto raised = raise_publish_request(maker.ctx, subject, "Today's bootstrapped curve");
    const auto id = boost::uuids::to_string(raised.id);
    REQUIRE(approval_lifecycle(maker.ctx)
                .decide(id, raised.version, "approve", decider.account.id, "")
                .state_code == "approved");

    const auto verdict = verdict_on_publish(maker.ctx, id, subject);
    REQUIRE(verdict.approved);
    REQUIRE(verdict.record.has_value());

    // The compute wrote the candidate's points before the raise; the apply
    // publishes them and computes nothing.
    CHECK(f.output_point_count() == 2);

    const auto published = record_publication(*f.party, *verdict.record, maker.account.username);
    CHECK(published.published_by == maker.account.username);
    REQUIRE(published.published_at.has_value());

    // The record is read back: who published it, when, and which request
    // authorised it.
    const auto read = f.published();
    REQUIRE(read.has_value());
    CHECK(read->request_id == raised.id);
    CHECK(read->published_by == maker.account.username);
    REQUIRE(read->published_at.has_value());
    CHECK(*read->published_at == *published.published_at);
    CHECK(read->as_of == as_of);
}

TEST_CASE("a_publish_of_another_curve_is_refused_and_names_both_subjects", tags) {
    curve_fixture f;
    const auto maker = seed_person(f.h);
    const auto decider = seed_person(f.h);
    const auto subject = f.subject();

    const auto raised = raise_publish_request(maker.ctx, subject, "Today's bootstrapped curve");
    const auto id = boost::uuids::to_string(raised.id);
    REQUIRE(approval_lifecycle(maker.ctx)
                .decide(id, raised.version, "approve", decider.account.id, "")
                .state_code == "approved");

    // The same person, approved for one curve, tries to publish another.
    const auto other_config = f.seed_second_curve();
    const auto other =
        resolve_publish_subject(*f.party, boost::uuids::to_string(other_config), as_of);
    const auto verdict = verdict_on_publish(maker.ctx, id, other);

    CHECK_FALSE(verdict.approved);
    // The refusal names the curve the request authorises and the curve asked for.
    CHECK(verdict.message.find("USD-SOFR-FIXTURE") != std::string::npos);
    CHECK(verdict.message.find("USD-SOFR-SECOND") != std::string::npos);
    CHECK(verdict.message.find("authorises") != std::string::npos);
}

TEST_CASE("a_publish_of_another_as_of_is_refused_and_names_both_instants", tags) {
    curve_fixture f;
    const auto maker = seed_person(f.h);
    const auto decider = seed_person(f.h);
    const auto subject = f.subject();

    const auto raised = raise_publish_request(maker.ctx, subject, "Today's bootstrapped curve");
    const auto id = boost::uuids::to_string(raised.id);
    REQUIRE(approval_lifecycle(maker.ctx)
                .decide(id, raised.version, "approve", decider.account.id, "")
                .state_code == "approved");

    auto other_as_of = subject;
    other_as_of.as_of = as_of + std::chrono::hours{24};
    const auto verdict = verdict_on_publish(maker.ctx, id, other_as_of);

    CHECK_FALSE(verdict.approved);
    CHECK(verdict.message.find("2026-03-02") != std::string::npos);
    CHECK(verdict.message.find("2026-03-03") != std::string::npos);
}

TEST_CASE("a_publish_of_another_party_is_refused", tags) {
    curve_fixture f;
    const auto maker = seed_person(f.h);
    const auto decider = seed_person(f.h);
    const auto subject = f.subject();

    const auto raised = raise_publish_request(maker.ctx, subject, "Today's bootstrapped curve");
    const auto id = boost::uuids::to_string(raised.id);
    REQUIRE(approval_lifecycle(maker.ctx)
                .decide(id, raised.version, "approve", decider.account.id, "")
                .state_code == "approved");

    // The party is the configuration's to say, so a call cannot state another
    // one: the attempt is made here against the gate directly, which is the only
    // path that could carry a party other than the configuration's.
    auto other_party = subject;
    other_party.party_id = boost::uuids::random_generator{}();
    const auto verdict = verdict_on_publish(maker.ctx, id, other_party);

    CHECK_FALSE(verdict.approved);
    CHECK(verdict.message.find("party") != std::string::npos);
}

TEST_CASE("a_request_that_already_published_is_refused_and_names_who_applied_it", tags) {
    curve_fixture f;
    const auto maker = seed_person(f.h);
    const auto decider = seed_person(f.h);
    const auto subject = f.subject();

    const auto raised = raise_publish_request(maker.ctx, subject, "Today's bootstrapped curve");
    const auto id = boost::uuids::to_string(raised.id);
    REQUIRE(approval_lifecycle(maker.ctx)
                .decide(id, raised.version, "approve", decider.account.id, "")
                .state_code == "approved");

    const auto first = verdict_on_publish(maker.ctx, id, subject);
    REQUIRE(first.approved);
    record_publication(*f.party, *first.record, maker.account.username);

    // The second attempt with the very same subject: one request publishes once.
    const auto second = verdict_on_publish(maker.ctx, id, subject);
    CHECK_FALSE(second.approved);
    CHECK(second.message.find("already published") != std::string::npos);
    CHECK(second.message.find(maker.account.username) != std::string::npos);
    CHECK(second.message.find("Raise a request for the next publish") != std::string::npos);
}

TEST_CASE("a_refused_publish_request_writes_nothing", tags) {
    curve_fixture f;
    const auto maker = seed_person(f.h);
    const auto decider = seed_person(f.h);
    const auto subject = f.subject();

    const auto raised = raise_publish_request(maker.ctx, subject, "A curve nobody checked");
    const auto id = boost::uuids::to_string(raised.id);
    const auto refused = approval_lifecycle(maker.ctx).decide(
        id, raised.version, "refuse", decider.account.id, "The fit is wrong");
    REQUIRE(refused.outcome == "ok");
    CHECK(refused.state_code == "refused");

    const auto verdict = verdict_on_publish(maker.ctx, id, subject);
    CHECK_FALSE(verdict.approved);
    CHECK(verdict.state_code == "refused");
    CHECK_FALSE(verdict.record.has_value());

    // A refusal publishes nothing: the candidate stays a candidate.
    CHECK_FALSE(f.published().has_value());
}

TEST_CASE("the_read_that_serves_the_curve_states_the_publisher_and_the_time", tags) {
    curve_fixture f;
    const auto maker = seed_person(f.h);
    const auto decider = seed_person(f.h);
    const auto subject = f.subject();

    // Before anybody publishes, the read serves the observations and says so:
    // a set nobody approved is not presented as a published one.
    CHECK_FALSE(f.snapshot().published_at.has_value());
    CHECK(f.snapshot().published_by.empty());
    CHECK(f.snapshot().approval_request_id.empty());

    const auto raised = raise_publish_request(maker.ctx, subject, "Today's bootstrapped curve");
    const auto id = boost::uuids::to_string(raised.id);
    REQUIRE(approval_lifecycle(maker.ctx)
                .decide(id, raised.version, "approve", decider.account.id, "")
                .state_code == "approved");

    const auto verdict = verdict_on_publish(maker.ctx, id, subject);
    REQUIRE(verdict.approved);
    const auto published = record_publication(*f.party, *verdict.record, maker.account.username);

    const auto snapshot = f.snapshot();
    REQUIRE(snapshot.success);
    CHECK(snapshot.published_by == maker.account.username);
    REQUIRE(snapshot.published_at.has_value());
    CHECK(*snapshot.published_at == *published.published_at);
    CHECK(snapshot.published_as_of == subject.as_of);
    CHECK(snapshot.approval_request_id == id);
}

TEST_CASE("an_approved_request_of_another_kind_does_not_permit_a_publish", tags) {
    curve_fixture f;
    const auto maker = seed_person(f.h);
    const auto decider = seed_person(f.h);

    approval_lifecycle lifecycle(maker.ctx);
    const auto kind = lifecycle.kind("iam.role_grant");
    REQUIRE(kind);
    const auto raised = lifecycle.raise(*kind, "Please", maker.account.id);
    const auto id = boost::uuids::to_string(raised.id);
    const auto approved = lifecycle.decide(id, raised.version, "approve", decider.account.id, "");
    REQUIRE(approved.state_code == "approved");

    const auto verdict = verdict_on_publish(maker.ctx, id, f.subject());
    CHECK_FALSE(verdict.approved);
    CHECK(verdict.state_code == "approved");
    CHECK(verdict.message.find("iam.role_grant") != std::string::npos);
}

TEST_CASE("a_kind_that_needs_no_approval_publishes_on_the_raise_itself", tags) {
    curve_fixture f;
    const auto maker = seed_person(f.h);
    zero_approval_kind zeroed(f.h);
    const auto subject = f.subject();

    // The raise is the whole decision: the request comes back approved, with no
    // second person standing in the act.
    const auto raised =
        raise_publish_request(maker.ctx, subject, "A synthetic curve nobody checks");
    const auto id = boost::uuids::to_string(raised.id);
    CHECK(raised.state_code == "approved");

    // The record says so: one approved request, and its decider is the system
    // rather than the asker.
    CHECK(raised.reason == "A synthetic curve nobody checks");
    approval_lifecycle lifecycle(maker.ctx);
    ores::inbox::repository::approval_decision_repository decisions;
    const auto written = decisions.read_latest_by_request_id(maker.ctx, id, 0, 10);
    REQUIRE(written.size() == 1);
    CHECK(written.front().decision_code == "approve");
    const auto system = lifecycle.system_actor_account_id();
    REQUIRE(system.has_value());
    CHECK(written.front().decided_by == *system);
    CHECK(written.front().decided_by != maker.account.id);
    CHECK(written.front().comment.find("marketdata.curve_publish") != std::string::npos);

    // The owning operation applies it at once, and answers with the instant and
    // the publisher the record holds. The publisher is the asker, because the
    // asker is the person who applied it.
    const auto verdict = verdict_on_publish(maker.ctx, id, subject);
    CHECK(verdict.approved);
    CHECK(verdict.state_code == "approved");
    REQUIRE(verdict.record.has_value());

    const auto published = record_publication(*f.party, *verdict.record, maker.account.username);
    CHECK(published.published_by == maker.account.username);
    REQUIRE(published.published_at.has_value());

    // The set is the one in use, and the record says which request authorised it.
    const auto read = f.published();
    REQUIRE(read.has_value());
    CHECK(read->request_id == raised.id);
    CHECK(read->published_by == maker.account.username);
    CHECK(f.output_point_count() == 2);
}

TEST_CASE("a_kind_that_needs_one_approval_publishes_nothing_until_a_person_answers", tags) {
    curve_fixture f;
    const auto maker = seed_person(f.h);
    const auto subject = f.subject();

    // The seeded count is one, so the same call only raises, exactly as before.
    const auto raised = raise_publish_request(maker.ctx, subject, "Today's bootstrapped curve");
    const auto id = boost::uuids::to_string(raised.id);
    CHECK(raised.state_code == "waiting");

    const auto verdict = verdict_on_publish(maker.ctx, id, subject);
    CHECK_FALSE(verdict.approved);
    CHECK(verdict.state_code == "waiting");
    CHECK_FALSE(f.published().has_value());
}

TEST_CASE("the_maker_permission_a_publish_asks_for_is_the_kinds_own", tags) {
    curve_fixture f;
    const auto maker = seed_person(f.h);

    // The pair is per kind: the operation asks the kind for the maker's code
    // rather than carrying one of its own, so a tenant that moves the maker moves
    // the gate with it.
    const auto publish = ores::marketdata::service::app::raise_permission_of(
        maker.ctx, ores::marketdata::service::app::curve_publish_kind_code);
    CHECK(publish == "marketdata::curve_bootstrap:publish");
    CHECK(publish == approval_lifecycle(maker.ctx)
                         .kind(std::string(curve_publish_kind_code))
                         ->raise_permission_code);

    // A withdrawal is raised by the account that may publish, as the withdrawal
    // journey states, so its kind names the same code.
    const auto withdrawal = ores::marketdata::service::app::raise_permission_of(
        maker.ctx, ores::marketdata::service::app::curve_withdrawal_kind_code);
    CHECK(withdrawal == "marketdata::curve_bootstrap:publish");

    // A kind that names no maker's code answers empty, and the operation then
    // keeps the rule it had rather than inventing one.
    const auto grant =
        ores::marketdata::service::app::raise_permission_of(maker.ctx, "iam.role_grant");
    CHECK(grant.empty());

    // A kind that does not exist is a failure and not an empty answer: the gate
    // must not read "no maker" from a kind it could not find.
    CHECK_THROWS(ores::marketdata::service::app::raise_permission_of(maker.ctx, "no.such_kind"));
}

TEST_CASE("a_persons_first_publish_of_a_curve_stores_its_candidate_and_raises", tags) {
    curve_fixture f;
    const auto maker = seed_person(f.h);
    REQUIRE_FALSE(
        ores::marketdata::service::app::curve_candidate_service::read(maker.ctx, f.config_id, as_of)
            .has_value());

    ores::marketdata::messaging::publish_curve_request publish;
    publish.bootstrap_config_id = boost::uuids::to_string(f.config_id);
    publish.as_of = as_of;
    publish.reason = "Today's bootstrapped curve";
    ores::marketdata::messaging::publish_curve_response answered;
    ores::marketdata::messaging::approval_gated_curve_publish_handler::answer(
        maker.ctx, publish, answered);

    CHECK(answered.status == ores::marketdata::service::app::publish_status_raised);
    CHECK(answered.state_code == "waiting");
    const auto candidate = ores::marketdata::service::app::curve_candidate_service::read(
        maker.ctx, f.config_id, as_of);
    REQUIRE(candidate.has_value());
    CHECK(candidate->failure_reason.empty());
    CHECK_FALSE(f.published().has_value());
}

TEST_CASE("a_publish_of_another_partys_curve_computes_nothing", tags) {
    curve_fixture f;
    const auto maker = seed_person(f.h);
    const auto elsewhere = boost::uuids::random_generator{}();
    const auto acting_elsewhere = f.h.context().with_party(
        f.h.tenant_id(), elsewhere, {elsewhere, f.party_id}, maker.account.username);

    ores::marketdata::messaging::publish_curve_request publish;
    publish.bootstrap_config_id = boost::uuids::to_string(f.config_id);
    publish.as_of = as_of;
    publish.reason = "Someone else's curve";
    ores::marketdata::messaging::publish_curve_response answered;
    // The person sees the curve's party, as an administrator does, but acts for another.
    CHECK_THROWS_WITH(ores::marketdata::messaging::approval_gated_curve_publish_handler::answer(
                          acting_elsewhere, publish, answered),
                      Catch::Matchers::ContainsSubstring("belongs to another party"));

    CHECK_FALSE(
        ores::marketdata::service::app::curve_candidate_service::read(*f.party, f.config_id, as_of)
            .has_value());
    CHECK(f.output_point_count() == 0);
}
