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
#include "ores.database/query_builder/execute.hpp"
#include "ores.iam.api/generators/account_generator.hpp"
#include "ores.iam.core/repository/account_repository.hpp"
#include "ores.inbox.core/service/approval_lifecycle.hpp"
#include "ores.logging/logger.hpp"
#include "ores.marketdata.core/repository/party_fixing_repository.hpp"
#include "ores.marketdata.service/app/party_fixing_statement.hpp"
#include "ores.refdata.api/generators/party_generator.hpp"
#include "ores.refdata.core/repository/party_repository.hpp"
#include "ores.testing/make_generation_context.hpp"
#include "ores.testing/scoped_database_helper.hpp"
#include <boost/uuid/random_generator.hpp>
#include <boost/uuid/uuid_io.hpp>
#include <catch2/catch_test_macros.hpp>
#include <chrono>
#include <exception>
#include <optional>
#include <string>

using ores::inbox::service::approval_lifecycle;
using ores::marketdata::service::app::party_fixing_statement;
using ores::marketdata::service::app::state_party_fixing;

namespace {

constexpr const char* party_fixing_tags = "[party_fixing_statement]";

/// A fixing no seeded series answers, so every value the read returns is the party's.
constexpr const char* fixing_address = "oresmd://ir/TST?type=fixing&index=ibor&name=STATED&tenor=1M";

[[nodiscard]] auto& test_lg() {
    static auto instance = ores::logging::make_logger("ores.marketdata.tests.party_fixing");
    return instance;
}

/**
 * @brief One party of a tenant, the person who states its fixings, and a
 * second person who answers them.
 *
 * The database refuses a decision by the person who asked, so an authorised
 * fixing needs an account that is not the maker's.
 */
struct party_fixture {
    party_fixture()
        : gctx(ores::testing::make_generation_context(h))
        , party_id(boost::uuids::random_generator{}()) {
        ores::refdata::repository::party_repository repo;
        auto p = ores::refdata::generators::generate_synthetic_party(gctx);
        p.id = party_id;
        p.version = 0;
        p.is_registration_default = false;
        for (const auto& e : repo.read_latest(h.context()))
            if (e.tenant_id == h.tenant_id() && !e.parent_party_id) {
                p.parent_party_id = e.id;
                break;
            }
        p.change_reason_code = "system.test";
        p.change_commentary = "party fixing fixture";
        repo.write(h.context(), p);

        const auto maker = seed_account();
        decider = seed_account().id;
        party = h.context().with_party(h.tenant_id(), party_id, {party_id}, maker.username);
    }

    ores::iam::domain::account seed_account() {
        auto a = ores::iam::generators::generate_synthetic_account(gctx);
        a.account_type = "service";
        a.change_reason_code = "system.test";
        a.change_commentary = "party fixing fixture";
        ores::iam::repository::account_repository{}.write(h.context(), a);
        return a;
    }

    [[nodiscard]] party_fixing_statement statement(const std::string& value = "0.0431") const {
        using namespace std::chrono;
        return party_fixing_statement{.party_id = {},
                                      .oresmd_uri = fixing_address,
                                      .fixing_date = year{2031} / month{3} / day{5},
                                      .value = value,
                                      .reason_code = "fixing.not_published",
                                      .explanation = "Taken from the publisher's page by hand."};
    }

    /// What the day reads for the party: the source and the value, or nothing.
    [[nodiscard]] std::string reads() {
        const auto rows = ores::database::query_builder::execute_parameterized_multi_column_query(
            *party,
            "select source || ':' || value"
            "  from ores_marketdata_party_fixing_fn($1::uuid, $2::uuid, $3, date '2031-03-05')",
            {h.tenant_id().to_string(), boost::uuids::to_string(party_id), fixing_address},
            test_lg(),
            "Reading the fixing a party reads for a day");
        if (rows.empty() || !rows.front()[0])
            return "none";
        return *rows.front()[0];
    }

    /// The account the statements are made as.
    [[nodiscard]] boost::uuids::uuid maker() {
        const auto me = approval_lifecycle(*party).actor_account_id();
        REQUIRE(me.has_value());
        return *me;
    }

    /// The state a request stands in.
    [[nodiscard]] std::string state_of(const std::string& request_id) {
        const auto request = approval_lifecycle(*party).request(request_id);
        REQUIRE(request.has_value());
        return request->state_code;
    }

    /// The decision a person makes on a request, and the state it leaves.
    std::string decide(const std::string& request_id,
                       const std::string& decision,
                       const boost::uuids::uuid& by) {
        approval_lifecycle lifecycle(*party);
        const auto request = lifecycle.request(request_id);
        REQUIRE(request.has_value());
        return lifecycle
            .decide(request_id, request->version, decision, by, "The page shows this value.")
            .state_code;
    }

    ores::testing::scoped_database_helper h;
    ores::utility::generation::generation_context gctx;
    boost::uuids::uuid party_id;
    boost::uuids::uuid decider;
    std::optional<ores::database::context> party;
};

}

TEST_CASE("a_stated_fixing_fixes_nothing_until_a_second_person_authorises_it", party_fixing_tags) {
    party_fixture f;

    const auto stated = state_party_fixing(*f.party, f.statement());

    REQUIRE(stated.success);
    CHECK(stated.state_code == "waiting");
    CHECK(f.reads() == "none");

    REQUIRE(f.decide(stated.request_id, "approve", f.decider) == "approved");
    CHECK(f.reads() == "party:0.0431");
}

TEST_CASE("the_person_who_stated_a_fixing_cannot_authorise_it", party_fixing_tags) {
    party_fixture f;

    const auto stated = state_party_fixing(*f.party, f.statement());
    REQUIRE(stated.success);

    // The inbox refuses the decision, by an answer or by an error, and either
    // way the request still waits and the day reads nothing.
    try {
        f.decide(stated.request_id, "approve", f.maker());
    } catch (const std::exception&) {
    }

    CHECK(f.state_of(stated.request_id) == "waiting");
    CHECK(f.reads() == "none");
}

TEST_CASE("a_withdrawn_statement_fixes_nothing_and_frees_the_day", party_fixing_tags) {
    party_fixture f;

    const auto first = state_party_fixing(*f.party, f.statement());
    REQUIRE(first.success);
    REQUIRE(f.decide(first.request_id, "withdraw", f.maker()) == "withdrawn");
    CHECK(f.reads() == "none");

    const auto second = state_party_fixing(*f.party, f.statement("0.0433"));
    CHECK(second.success);
}

TEST_CASE("a_stated_fixing_is_recorded_against_the_party_and_the_person", party_fixing_tags) {
    party_fixture f;

    const auto stated = state_party_fixing(*f.party, f.statement());
    REQUIRE(stated.success);

    const auto stored = ores::marketdata::repository::party_fixing_repository{}
                            .read_latest_by_request(*f.party, stated.request_id);
    REQUIRE(stored.has_value());
    CHECK(stored->party_id == f.party_id);
    CHECK(stored->oresmd_uri == fixing_address);
    CHECK(stored->value == "0.0431");
    CHECK(stored->reason_code == "fixing.not_published");
    CHECK(stored->explanation == "Taken from the publisher's page by hand.");
    CHECK_FALSE(stored->modified_by.empty());

    approval_lifecycle lifecycle(*f.party);
    const auto request = lifecycle.request(stated.request_id);
    REQUIRE(request.has_value());
    CHECK(request->kind_code == "marketdata.party_fixing");
    CHECK(request->requested_by == *lifecycle.actor_account_id());
}

TEST_CASE("a_day_with_a_statement_waiting_refuses_a_second_one_and_names_it", party_fixing_tags) {
    party_fixture f;

    const auto first = state_party_fixing(*f.party, f.statement());
    REQUIRE(first.success);

    const auto second = state_party_fixing(*f.party, f.statement("0.0433"));

    CHECK_FALSE(second.success);
    CHECK(second.message.find(first.request_id) != std::string::npos);
}

TEST_CASE("a_decided_day_may_be_stated_again_and_the_later_value_is_read", party_fixing_tags) {
    party_fixture f;

    const auto first = state_party_fixing(*f.party, f.statement());
    REQUIRE(first.success);
    REQUIRE(f.decide(first.request_id, "approve", f.decider) == "approved");

    const auto second = state_party_fixing(*f.party, f.statement("0.0433"));
    REQUIRE(second.success);
    CHECK(f.reads() == "party:0.0431");

    REQUIRE(f.decide(second.request_id, "approve", f.decider) == "approved");
    CHECK(f.reads() == "party:0.0433");
}

TEST_CASE("a_statement_the_store_would_refuse_is_refused_in_words", party_fixing_tags) {
    party_fixture f;

    SECTION("a value that is not a number") {
        const auto answer = state_party_fixing(*f.party, f.statement("about four"));
        CHECK_FALSE(answer.success);
        CHECK(answer.message.find("decimal") != std::string::npos);
    }
    SECTION("a reason outside the fixing category") {
        auto s = f.statement();
        s.reason_code = "common.stale_data";
        const auto answer = state_party_fixing(*f.party, s);
        CHECK_FALSE(answer.success);
        CHECK(answer.message.find("fixing category") != std::string::npos);
    }
    SECTION("no explanation") {
        auto s = f.statement();
        s.explanation.clear();
        const auto answer = state_party_fixing(*f.party, s);
        CHECK_FALSE(answer.success);
        CHECK(answer.message.find("Explain") != std::string::npos);
    }
    SECTION("an address that is not a fixing's") {
        auto s = f.statement();
        s.oresmd_uri = "oresmd://fx/EUR?type=quote&instrument=fx_spot&quote=rate&ccy=USD";
        const auto answer = state_party_fixing(*f.party, s);
        CHECK_FALSE(answer.success);
        CHECK(answer.message.find("oresmd address") != std::string::npos);
    }
    SECTION("another party") {
        auto s = f.statement();
        s.party_id = boost::uuids::to_string(boost::uuids::random_generator{}());
        const auto answer = state_party_fixing(*f.party, s);
        CHECK_FALSE(answer.success);
        CHECK(answer.message.find("another party") != std::string::npos);
    }

    CHECK(f.reads() == "none");
}
