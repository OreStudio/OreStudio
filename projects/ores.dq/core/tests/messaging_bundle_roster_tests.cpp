/** -*- mode: c++-ts-mode; tab-width: 4; indent-tabs-mode: nil -*-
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
/**
 * The bundle roster verb, driven through the handler.
 *
 * The roster is the answer the coverage screen cannot build from the entity
 * reads: the level each bundle publishes at, how many datasets it carries, and
 * for the bundle a caller names, what each member has staged. Four facts pin
 * it: every bundle is named with its level, naming a bundle returns its members
 * in the bundle's own order, the members carry the counts the SQL function
 * returns, and the verb asks for the read and not the write.
 */
#include "ores.database/query_builder/execute.hpp"
#include "ores.dq.api/messaging/bundle_roster_protocol.hpp"
#include "ores.dq.core/messaging/roster_handler.hpp"
#include "ores.dq.core/service/publish_service.hpp"
#include "ores.nats/domain/headers.hpp"
#include "ores.nats/service/client.hpp"
#include "ores.testing/handler_test_support.hpp"
#include "ores.testing/nats_options_helper.hpp"
#include "ores.testing/scoped_database_helper.hpp"
#include "ores.utility/uuid/tenant_id.hpp"
#include <boost/uuid/random_generator.hpp>
#include <boost/uuid/uuid_io.hpp>
#include <algorithm>
#include <catch2/catch_test_macros.hpp>
#include <optional>
#include <string>
#include <utility>
#include <vector>

namespace {

ores::logging::logger_t& lg_for_tests() {
    static auto instance = ores::logging::make_logger("ores.dq.tests.roster");
    return instance;
}

const std::string roster_subject("ores.test.dq.bundle_roster.");
const std::string roster_method("bundle_roster");

/**
 * @brief The roster handler on a subject of its own, over the test tenant.
 */
struct bundle_roster_fixture {
    ores::testing::scoped_database_helper db;
    ores::nats::service::client nats;
    ores::testing::handler_test_keys keys;
    std::vector<ores::nats::service::subscription> subs;

    bundle_roster_fixture()
        : nats(ores::testing::make_nats_options()) {
        nats.connect();
        REQUIRE(nats.is_connected());
        subs.push_back(nats.queue_subscribe(
            roster_subject + roster_method, "ores.test", [this](ores::nats::message m) {
                ores::dq::messaging::roster_handler(
                    nats, db.context(), std::optional(keys.verifier()))
                    .bundle_roster(std::move(m));
            }));
    }

    /**
     * @brief Asks for the roster, or for one bundle of it.
     *
     * The caller holds the read the verb asks for, so a refusal names the
     * permission gate and never the data.
     */
    ores::dq::messaging::bundle_roster_response roster(const std::string& bundle_code = "",
                                                       std::vector<std::string> permissions = {
                                                           "dq::datasets:read"}) {
        const auto token = keys.token_without_party(db.tenant_id().to_string(), permissions);
        ores::dq::messaging::bundle_roster_request req;
        req.bundle_code = bundle_code;

        return ask(req, token);
    }

    /** Asks the roster for the bundle that carries one dataset. */
    ores::dq::messaging::bundle_roster_response roster_of_dataset(const std::string& dataset_code) {
        const auto token =
            keys.token_without_party(db.tenant_id().to_string(), {"dq::datasets:read"});
        ores::dq::messaging::bundle_roster_request req;
        req.dataset_code = dataset_code;

        return ask(req, token);
    }

    ores::dq::messaging::bundle_roster_response
    ask(const ores::dq::messaging::bundle_roster_request& req, const std::string& token) {

        const auto reply = ores::testing::request(nats, roster_subject + roster_method, token, req);
        const auto decoded =
            ores::testing::decode_reply<ores::dq::messaging::bundle_roster_response>(reply);
        REQUIRE(decoded);
        return *decoded;
    }
};

const ores::dq::messaging::bundle_roster_bundle*
find_bundle(const ores::dq::messaging::bundle_roster_response& resp, const std::string& code) {
    const auto it = std::find_if(
        resp.bundles.begin(), resp.bundles.end(), [&](const auto& b) { return b.code == code; });
    return it == resp.bundles.end() ? nullptr : &*it;
}

} // namespace

TEST_CASE("the roster names every bundle with the level it publishes at", "[messaging][roster]") {
    bundle_roster_fixture f;
    const auto resp = f.roster();

    REQUIRE(resp.success);
    CHECK(resp.error_message.empty());
    REQUIRE_FALSE(resp.bundles.empty());

    const auto* world = find_bundle(resp, "world");
    REQUIRE(world != nullptr);
    CHECK(world->level == "world");
    CHECK(world->dataset_count > 0);

    const auto* core = find_bundle(resp, "system_core");
    REQUIRE(core != nullptr);
    CHECK(core->level == "platform");

    // The level admits the caller or it does not, and the roster states which: a
    // tenant publishes its own bundles, and a platform or world bundle writes into
    // the system tenant once, so a tenant is not offered it.
    const auto* tenant_defaults = find_bundle(resp, "tenant_defaults");
    if (tenant_defaults != nullptr) {
        CHECK(tenant_defaults->caller_may_publish);
    }
    CHECK_FALSE(core->caller_may_publish);
    if (world != nullptr) {
        CHECK_FALSE(world->caller_may_publish);
    }

    // A roster that names no bundle states no members: the counts cost a scan
    // per member and are taken only for the bundle a caller names.
    CHECK(world->members.empty());
}

TEST_CASE("naming a bundle returns its members with what each has staged", "[messaging][roster]") {
    bundle_roster_fixture f;
    const auto resp = f.roster("world");

    REQUIRE(resp.success);
    const auto* world = find_bundle(resp, "world");
    REQUIRE(world != nullptr);
    REQUIRE_FALSE(world->members.empty());

    // The members arrive in the bundle's own order and none is a placeholder.
    const auto ordered = std::is_sorted(
        world->members.begin(), world->members.end(), [](const auto& left, const auto& right) {
            return left.display_order < right.display_order;
        });
    CHECK(ordered);
    CHECK(world->members.front().display_order == 1);
    for (const auto& member : world->members) {
        CHECK_FALSE(member.dataset_code.empty());
        CHECK_FALSE(member.artefact_type.empty());
        // The presence of the dataset row, its artefact type and its target
        // subject is stated as a fact, so the screen reads a flag and never a
        // sentence the server wrote about a missing row.
        CHECK(member.has_dataset);
        CHECK(member.has_artefact_type);
        CHECK_FALSE(member.target_subject.empty());
    }

    // The counts are the function's, not a number this handler invented.
    ores::dq::service::publish_service svc(f.db.context());
    const auto direct = svc.list_bundle_members("world");
    REQUIRE(direct.size() == world->members.size());
    for (std::size_t i = 0; i < direct.size(); ++i) {
        CHECK(world->members[i].dataset_code == direct[i].dataset_code);
        CHECK(world->members[i].staged_count == direct[i].staged_count);
        CHECK(world->members[i].is_publishable == direct[i].is_publishable);
    }

    // The world bundle stages real rows, so at least one member counts above
    // zero; a run that returned all zeroes would be the failure this exists for.
    const auto staged = std::any_of(world->members.begin(),
                                    world->members.end(),
                                    [](const auto& member) { return member.staged_count > 0; });
    CHECK(staged);
}

TEST_CASE("a member states the rows its newest run wrote, and nothing older",
          "[messaging][roster]") {
    bundle_roster_fixture f;
    const auto named = f.roster("world");
    REQUIRE(named.success);
    const auto* world = find_bundle(named, "world");
    REQUIRE(world != nullptr);
    REQUIRE(world->members.size() > 1);

    // A member whose run this test has not recorded yet: the store may already
    // hold runs for some members, so the fixture is a member it does not hold one
    // for, and the test records the run itself.
    const auto member_of = [&](const ores::dq::messaging::bundle_roster_response& resp) {
        const auto* bundle = find_bundle(resp, "world");
        REQUIRE(bundle != nullptr);
        return std::find_if(bundle->members.begin(), bundle->members.end(), [](const auto& m) {
            return !m.last_run.has_run;
        });
    };
    const auto before = member_of(named);
    if (before == world->members.end()) {
        SUCCEED("the store already holds a run for every member of world");
        return;
    }
    const auto dataset_code = before->dataset_code;
    const auto member_index =
        static_cast<std::size_t>(std::distance(world->members.begin(), before));

    auto ctx = f.db.context();
    const auto dataset_id = [&] {
        const auto rows = ores::database::query_builder::execute_parameterized_multi_column_query(
            ctx,
            "SELECT id::text FROM ores_dq_datasets_tbl WHERE code = $1 "
            "AND valid_to = ores_utility_infinity_timestamp_fn()",
            {dataset_code},
            lg_for_tests(),
            "Reading a dataset id");
        REQUIRE_FALSE(rows.empty());
        return *rows.front().front();
    }();
    const auto instance_id = boost::uuids::to_string(boost::uuids::random_generator()());
    const auto record = [&](std::int64_t inserted, std::int64_t updated, std::int64_t skipped) {
        ores::database::query_builder::execute_parameterized_multi_column_query(
            ctx,
            "SELECT ores_dq_record_publication_fn($1::uuid, $2::uuid, $3, $4, $5, $6, 0, $7, "
            "$8::jsonb)",
            {dataset_id,
             instance_id,
             "upsert",
             std::to_string(inserted),
             std::to_string(updated),
             std::to_string(skipped),
             "published",
             "[]"},
            lg_for_tests(),
            "Recording a publication");
    };
    record(3, 1, 2);
    record(5, 0, 0);

    const auto after = f.roster("world");
    REQUIRE(after.success);
    const auto* reWorld = find_bundle(after, "world");
    REQUIRE(reWorld != nullptr);
    const auto& member = reWorld->members.at(member_index);

    // The newest run answers the member, so the second run's counts are the ones
    // stated and the first run's are not added to them.
    CHECK(member.last_run.has_run);
    CHECK(member.last_run.inserted == 5);
    CHECK(member.last_run.updated == 0);
    CHECK(member.last_run.skipped == 0);
    CHECK(member.last_run.outcome == "published");
    CHECK(member.last_run.instance_id == instance_id);
    CHECK_FALSE(member.last_run.published_at.empty());

    // Another member states its own run and not this one's, so one publish does
    // not make a bundle look published.
    for (std::size_t i = 0; i < reWorld->members.size(); ++i) {
        if (i == member_index) {
            continue;
        }
        CHECK(reWorld->members[i].last_run.instance_id != instance_id);
    }
}

TEST_CASE("a failed run states its outcome and what it said", "[messaging][roster]") {
    bundle_roster_fixture f;
    const auto named = f.roster("world");
    REQUIRE(named.success);
    const auto* world = find_bundle(named, "world");
    REQUIRE(world != nullptr);
    REQUIRE_FALSE(world->members.empty());
    const auto dataset_code = world->members.front().dataset_code;

    // The log is written by the step, and this reads it back the way a dataset's
    // page does: a failed run states its outcome and the error the target raised.
    auto ctx = f.db.context();
    const auto sql = "SELECT ores_dq_record_publication_fn($1::uuid, $2::uuid, $3, 0, 0, 0, 0, $4, "
                     "$5::jsonb)";
    const auto dataset_id = [&] {
        const auto rows = ores::database::query_builder::execute_parameterized_multi_column_query(
            ctx,
            "SELECT id::text FROM ores_dq_datasets_tbl WHERE code = $1 "
            "AND valid_to = ores_utility_infinity_timestamp_fn()",
            {dataset_code},
            lg_for_tests(),
            "Reading a dataset id");
        REQUIRE_FALSE(rows.empty());
        return *rows.front().front();
    }();
    const auto instance_id = boost::uuids::to_string(boost::uuids::random_generator()());
    ores::database::query_builder::execute_parameterized_multi_column_query(
        ctx,
        sql,
        {dataset_id,
         instance_id,
         "upsert",
         "failed",
         R"([{"severity":"error","text":"the target refused the rows"}])"},
        lg_for_tests(),
        "Recording a failed publication");

    ores::dq::service::publish_service svc(f.db.context());
    const auto runs = svc.list_dataset_publications(dataset_code);
    REQUIRE_FALSE(runs.empty());
    CHECK(runs.front().outcome == "failed");
    CHECK(runs.front().messages.find("the target refused the rows") != std::string::npos);
}

TEST_CASE("naming a dataset answers the bundle that carries it", "[messaging][roster]") {
    bundle_roster_fixture f;
    const auto named = f.roster("world");
    REQUIRE(named.success);
    const auto* world = find_bundle(named, "world");
    REQUIRE(world != nullptr);
    REQUIRE_FALSE(world->members.empty());
    const auto dataset_code = world->members.front().dataset_code;

    // A dataset's own page knows the dataset and not its bundle, so the roster
    // resolves the one from the other.
    const auto resp = f.roster_of_dataset(dataset_code);
    REQUIRE(resp.success);
    const auto* found = find_bundle(resp, "world");
    REQUIRE(found != nullptr);
    REQUIRE_FALSE(found->members.empty());
    CHECK(found->members.size() == world->members.size());
    CHECK(found->members.front().dataset_code == dataset_code);
}

TEST_CASE("a bundle that carries nothing answers no members", "[messaging][roster]") {
    bundle_roster_fixture f;
    const auto resp = f.roster("no_such_bundle_at_all");

    REQUIRE(resp.success);
    CHECK(find_bundle(resp, "no_such_bundle_at_all") == nullptr);
}

TEST_CASE("the roster asks for the read and not the write", "[messaging][roster]") {
    bundle_roster_fixture f;

    // A caller holding the write and not the read is refused, and the refusal
    // is an error reply rather than a roster that says it failed: the verb
    // never reaches the data.
    const auto token =
        f.keys.token_without_party(f.db.tenant_id().to_string(), {"dq::datasets:write"});
    ores::dq::messaging::bundle_roster_request req;
    const auto reply = ores::testing::request(f.nats, roster_subject + roster_method, token, req);

    REQUIRE(reply.headers.contains(std::string(ores::nats::headers::x_error)));
    CHECK(reply.headers.at(std::string(ores::nats::headers::x_error)) == "forbidden");
}
