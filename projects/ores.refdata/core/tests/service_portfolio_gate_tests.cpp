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
#include "ores.inbox.core/repository/approval_policy_repository.hpp"
#include "ores.refdata.core/service/portfolio_service.hpp"
#include "ores.refdata.service/service/portfolio_proposal.hpp"
#include "ores.service/messaging/approval_gate.hpp"
#include "ores.utility/domain/protocol.hpp"
#include "portfolio_proposal_fixtures.hpp"
#include <boost/uuid/uuid_io.hpp>
#include <catch2/catch_test_macros.hpp>
#include <stdexcept>
#include <string>

// The approval policy gates the portfolio. A write that does not carry out a line of
// an approved request is refused with approval_required, and nothing is
// written. These cases call the service the handlers call, as an ordinary
// caller does, so they say what a script or another client would meet.

namespace {

using namespace ores::refdata::tests;
using ores::refdata::service::portfolio_proposal_service;
using ores::refdata::service::portfolio_service;
using ores::utility::domain::outcome;
using ores::utility::domain::precondition;
using ores::utility::domain::precondition_kind;

ores::refdata::messaging::portfolio_write
portfolio_write_of(const ores::refdata::domain::portfolio_change& l) {
    return {.id = l.entity_id,
            .party_id = l.party_id,
            .name = l.name,
            .description = l.description,
            .parent_portfolio_id = l.parent_portfolio_id,
            .owner_unit_id = l.owner_unit_id,
            .purpose_type = l.purpose_type,
            .aggregation_ccy = l.aggregation_ccy,
            .is_virtual = l.is_virtual,
            .sandbox_id = l.sandbox_id,
            .status = l.status};
}

ores::refdata::messaging::put_portfolio_request
portfolio_put_of(const ores::refdata::domain::portfolio_change& l, precondition claim) {
    ores::refdata::messaging::put_portfolio_request req;
    req.change.write = portfolio_write_of(l);
    req.change.precondition = claim;
    req.intent = {"system.test", "A gate test"};
    return req;
}

precondition portfolio_creates() {
    return {precondition_kind::must_not_exist, std::nullopt};
}

precondition portfolio_reads(int version) {
    return {precondition_kind::must_match_version, static_cast<std::uint32_t>(version)};
}

}

TEST_CASE("a_gated_put_with_no_request_writes_nothing_and_answers_approval_required",
          "[portfolio_gate]") {
    ores::testing::scoped_database_helper h;
    const auto w = seed_world(h);
    portfolio_service svc(w.ctx);
    const auto line = new_portfolio_line(h, w);

    const auto response = svc.put_portfolio(portfolio_put_of(line, portfolio_creates()));

    CHECK(response.result.outcome == outcome::denied);
    CHECK(response.result.code == "approval_required");
    CHECK_FALSE(svc.get_portfolio(line.entity_id).has_value());
}

TEST_CASE("a_change_to_a_gated_column_is_refused_and_the_live_row_is_left_as_it_was",
          "[portfolio_gate]") {
    ores::testing::scoped_database_helper h;
    const auto w = seed_world(h);
    portfolio_service svc(w.ctx);
    const auto created = new_portfolio_line(h, w);
    const auto live = make_live(w, created);
    auto edit = edit_line(live, created);
    edit.status = live.status == "Active" ? "Inactive" : "Active";

    const auto response = svc.put_portfolio(portfolio_put_of(edit, portfolio_reads(live.version)));

    CHECK(response.result.code == "approval_required");
    const auto after = svc.get_portfolio(live.id);
    REQUIRE(after.has_value());
    CHECK(after->status == live.status);
    CHECK(after->version == live.version);
}

TEST_CASE("a_removal_the_policy_gates_is_refused_and_the_row_stays", "[portfolio_gate]") {
    ores::testing::scoped_database_helper h;
    const auto w = seed_world(h);
    portfolio_service svc(w.ctx);
    const auto live = make_live(w, new_portfolio_line(h, w));
    ores::refdata::messaging::delete_portfolio_request req;
    req.removal.key.name = live.name;
    req.removal.precondition = portfolio_reads(live.version);
    req.intent = {"system.test", "A gate test"};

    const auto response = svc.delete_portfolio(req);

    CHECK(response.result.code == "approval_required");
    CHECK(svc.get_portfolio(live.id).has_value());
}

TEST_CASE("a_batch_removal_the_policy_gates_is_refused_and_the_rows_stay", "[portfolio_gate]") {
    ores::testing::scoped_database_helper h;
    const auto w = seed_world(h);
    portfolio_service svc(w.ctx);
    const auto live = make_live(w, new_portfolio_line(h, w));
    ores::refdata::messaging::delete_many_portfolios_request req;
    ores::refdata::messaging::portfolio_removal removal;
    removal.key.name = live.name;
    req.removals.push_back(removal);
    req.intent = {"system.test", "A gate test"};

    const auto response = svc.delete_many_portfolios(req);

    CHECK(response.result.code == "approval_required");
    CHECK(svc.get_portfolio(live.id).has_value());
}

TEST_CASE("an_approved_request_opens_the_gate_for_the_line_it_holds", "[portfolio_gate]") {
    ores::testing::scoped_database_helper h;
    const auto w = seed_world(h);
    const auto line = new_portfolio_line(h, w);
    const auto proposal = portfolio_proposal_service(w.ctx).raise({line}, "Open the desk");
    REQUIRE(proposal.request);
    approve_every_part(w, h, *proposal.request);
    portfolio_service svc(w.ctx);
    svc.carry_out_request(boost::uuids::to_string(proposal.request->id));

    const auto response = svc.put_portfolio(portfolio_put_of(line, portfolio_creates()));

    CHECK(response.result.outcome == outcome::ok);
    CHECK(svc.get_portfolio(line.entity_id).has_value());
}

TEST_CASE("a_request_that_is_not_yet_approved_opens_nothing", "[portfolio_gate]") {
    ores::testing::scoped_database_helper h;
    const auto w = seed_world(h);
    const auto line = new_portfolio_line(h, w);
    const auto proposal = portfolio_proposal_service(w.ctx).raise({line}, "Open the desk");
    REQUIRE(proposal.request);
    portfolio_service svc(w.ctx);
    svc.carry_out_request(boost::uuids::to_string(proposal.request->id));

    const auto response = svc.put_portfolio(portfolio_put_of(line, portfolio_creates()));

    CHECK(response.result.code == "approval_required");
    CHECK_FALSE(svc.get_portfolio(line.entity_id).has_value());
}

TEST_CASE("an_approved_request_opens_no_write_it_does_not_hold", "[portfolio_gate]") {
    ores::testing::scoped_database_helper h;
    const auto w = seed_world(h);
    const auto held = new_portfolio_line(h, w);
    const auto other = new_portfolio_line(h, w);
    const auto proposal = portfolio_proposal_service(w.ctx).raise({held}, "Open one desk");
    REQUIRE(proposal.request);
    approve_every_part(w, h, *proposal.request);
    portfolio_service svc(w.ctx);
    svc.carry_out_request(boost::uuids::to_string(proposal.request->id));

    const auto response = svc.put_portfolio(portfolio_put_of(other, portfolio_creates()));

    CHECK(response.result.code == "approval_required");
    CHECK_FALSE(svc.get_portfolio(other.entity_id).has_value());
}

TEST_CASE("an_approved_request_opens_no_write_that_claims_another_version", "[portfolio_gate]") {
    ores::testing::scoped_database_helper h;
    const auto w = seed_world(h);
    const auto created = new_portfolio_line(h, w);
    const auto live = make_live(w, created);
    auto edit = edit_line(live, created);
    edit.status = live.status == "Active" ? "Inactive" : "Active";
    const auto proposal = portfolio_proposal_service(w.ctx).raise({edit}, "Change the status");
    REQUIRE(proposal.request);
    approve_every_part(w, h, *proposal.request);
    portfolio_service svc(w.ctx);
    svc.carry_out_request(boost::uuids::to_string(proposal.request->id));

    const auto response =
        svc.put_portfolio(portfolio_put_of(edit, portfolio_reads(live.version + 1)));

    CHECK(response.result.code == "approval_required");
}

TEST_CASE("a_line_opens_the_gate_once", "[portfolio_gate]") {
    ores::testing::scoped_database_helper h;
    const auto w = seed_world(h);
    const auto line = new_portfolio_line(h, w);
    portfolio_proposal_service proposals(w.ctx);
    const auto proposal = proposals.raise({line}, "Open the desk");
    REQUIRE(proposal.request);
    approve_every_part(w, h, *proposal.request);
    const auto id = boost::uuids::to_string(proposal.request->id);
    REQUIRE(proposals.apply(id).applied);
    portfolio_service svc(w.ctx);
    svc.carry_out_request(id);
    auto again = edit_line(*svc.get_portfolio(line.entity_id), line);
    again.base_version = 0;

    const auto response = svc.put_portfolio(portfolio_put_of(again, portfolio_creates()));

    CHECK_FALSE(response.result.outcome == outcome::ok);
}

TEST_CASE("a_rehearsal_is_let_through_the_gate_and_leaves_nothing_behind", "[portfolio_gate]") {
    ores::testing::scoped_database_helper h;
    const auto w = seed_world(h);
    const auto line = new_portfolio_line(h, w);
    {
        // The transaction is never committed, as a preview's is not.
        ores::database::repository::unit_of_work uow(w.ctx);
        portfolio_service rehearsal(uow.ctx());
        rehearsal.rehearse();

        const auto response = rehearsal.put_portfolio(portfolio_put_of(line, portfolio_creates()));

        CHECK(response.result.outcome == outcome::ok);
    }

    CHECK_FALSE(portfolio_service(w.ctx).get_portfolio(line.entity_id).has_value());
}

TEST_CASE("the_in_process_save_and_remove_methods_are_refused_for_a_gated_entity",
          "[portfolio_gate]") {
    ores::testing::scoped_database_helper h;
    const auto w = seed_world(h);
    portfolio_service svc(w.ctx);
    const auto live = make_live(w, new_portfolio_line(h, w));

    CHECK_THROWS_AS(svc.save_portfolio(live), std::logic_error);
    CHECK_THROWS_AS(svc.save_portfolios({live}), std::logic_error);
    CHECK_THROWS_AS(svc.delete_portfolio(live.id), std::logic_error);
    CHECK_THROWS_AS(svc.delete_portfolios({boost::uuids::to_string(live.id)}), std::logic_error);
    CHECK(svc.get_portfolio(live.id).has_value());
}

TEST_CASE("the_policy_answers_free_required_or_approved_and_reads_a_bad_request_id_as_none",
          "[portfolio_gate]") {
    using ores::service::messaging::gate_verdict;
    using ores::service::messaging::gate_verdict_of;
    ores::testing::scoped_database_helper h;
    const auto w = seed_world(h);
    const auto line = new_portfolio_line(h, w);
    const auto proposal = portfolio_proposal_service(w.ctx).raise({line}, "Open the desk");
    REQUIRE(proposal.request);
    const auto id = boost::uuids::to_string(proposal.request->id);

    CHECK(gate_verdict_of(w.ctx, "portfolio", "put", {"description"}, "") ==
          gate_verdict::required);
    CHECK(gate_verdict_of(w.ctx, "portfolio", "put", {"status"}, "") == gate_verdict::required);
    CHECK(gate_verdict_of(w.ctx, "portfolio", "put", {"status"}, "not-a-uuid") ==
          gate_verdict::required);
    CHECK(gate_verdict_of(w.ctx, "portfolio", "put", {"status"}, id) == gate_verdict::required);
    approve_every_part(w, h, *proposal.request);
    CHECK(gate_verdict_of(w.ctx, "portfolio", "put", {"status"}, id) == gate_verdict::approved);
}
