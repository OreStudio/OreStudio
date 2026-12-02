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
 * The bundle publish plan verb, driven through the handler.
 *
 * The plan is what a screen reads before it starts a run, and the claim it makes
 * is the run itself: the datasets in the order the closure dispatches them, and
 * which of them will not run. Three facts pin it: the run is the publish's own
 * resolution and not the bundle's member list, the positions are one sequence,
 * and an optional member runs only when the caller opts in.
 */
#include "ores.database/query_builder/execute.hpp"
#include "ores.dq.api/messaging/bundle_publish_plan_protocol.hpp"
#include "ores.dq.core/messaging/plan_handler.hpp"
#include "ores.dq.core/service/publish_service.hpp"
#include "ores.nats/domain/headers.hpp"
#include "ores.nats/service/client.hpp"
#include "ores.testing/handler_test_support.hpp"
#include "ores.testing/nats_options_helper.hpp"
#include "ores.testing/scoped_database_helper.hpp"
#include "ores.utility/uuid/tenant_id.hpp"
#include <algorithm>
#include <catch2/catch_test_macros.hpp>
#include <optional>
#include <string>
#include <vector>

namespace {

/** The logger the SQL helpers need, named apart from the other suites. */
ores::logging::logger_t& plan_sql_lg() {
    static auto instance = ores::logging::make_logger("ores.dq.tests.plan");
    return instance;
}

const std::string plan_subject("ores.test.dq.bundle_publish_plan.");
const std::string plan_method("bundle_publish_plan");

/**
 * @brief The plan handler on a subject of its own, over the test tenant.
 */
struct bundle_publish_plan_fixture {
    ores::testing::scoped_database_helper db;
    ores::nats::service::client nats;
    ores::testing::handler_test_keys keys;
    std::vector<ores::nats::service::subscription> subs;

    bundle_publish_plan_fixture()
        : nats(ores::testing::make_nats_options()) {
        nats.connect();
        REQUIRE(nats.is_connected());
        subs.push_back(nats.queue_subscribe(
            plan_subject + plan_method, "ores.test", [this](ores::nats::message m) {
                ores::dq::messaging::plan_handler(
                    nats, db.context(), std::optional(keys.verifier()))
                    .bundle_publish_plan(std::move(m));
            }));
    }

    /** Asks what publishing @p bundle_code would dispatch, opting in to nothing. */
    ores::dq::messaging::bundle_publish_plan_response plan(const std::string& bundle_code,
                                                           std::vector<std::string> opted_in = {}) {
        const auto token =
            keys.token_without_party(db.tenant_id().to_string(), {"dq::datasets:read"});

        ores::dq::messaging::bundle_publish_plan_request req;
        req.bundle_code = bundle_code;
        req.opted_in_datasets = std::move(opted_in);

        const auto reply = ores::testing::request(nats, plan_subject + plan_method, token, req);
        const auto decoded =
            ores::testing::decode_reply<ores::dq::messaging::bundle_publish_plan_response>(reply);
        REQUIRE(decoded);
        return *decoded;
    }
};

std::vector<const ores::dq::messaging::bundle_publish_plan_entry*>
in_the_run(const ores::dq::messaging::bundle_publish_plan_response& resp) {
    std::vector<const ores::dq::messaging::bundle_publish_plan_entry*> run;
    for (const auto& entry : resp.entries) {
        if (entry.in_run)
            run.push_back(&entry);
    }
    return run;
}

} // namespace

TEST_CASE("the plan dispatches the closure, and not the bundle's member list",
          "[messaging][plan]") {
    bundle_publish_plan_fixture f;
    const auto resp = f.plan("world");

    REQUIRE(resp.success);
    REQUIRE_FALSE(resp.entries.empty());
    CHECK(resp.level == "world");

    // The run is the publish's own resolution. A plan derived from the members
    // alone would state 40 datasets for a bundle that dispatches 41.
    ores::dq::service::publish_service svc(f.db.context());
    const auto publishable = svc.list_bundle_publishable_datasets("world");
    REQUIRE_FALSE(publishable.empty());

    const auto run = in_the_run(resp);
    const auto always = std::count_if(
        publishable.begin(), publishable.end(), [](const auto& one) { return !one.optional; });
    CHECK(run.size() == static_cast<std::size_t>(always));

    for (const auto& entry : publishable) {
        if (entry.optional)
            continue;
        const auto found = std::find_if(resp.entries.begin(), resp.entries.end(), [&](auto& one) {
            return one.dataset_code == entry.dataset_code;
        });
        REQUIRE(found != resp.entries.end());
        CHECK(found->in_run);
        CHECK(found->position > 0);
        // The subject the step calls is the one the publish would call, so the
        // screen can say which service a step asks.
        CHECK(found->target_subject == entry.target_subject);
    }

    // At least one dataset is dispatched that the bundle does not list: a
    // prerequisite of a member. Without it the plan would be the member list.
    const auto dependency =
        std::find_if(resp.entries.begin(), resp.entries.end(), [](const auto& entry) {
            return entry.in_run && !entry.is_member;
        });
    CHECK(dependency != resp.entries.end());

    // The positions are one sequence in the order the entries are stated, which
    // is the order the run proceeds in.
    int expected = 1;
    for (const auto* entry : run) {
        CHECK(entry->position == expected);
        ++expected;
    }
}

TEST_CASE("a dataset the run leaves out states no place in it", "[messaging][plan]") {
    bundle_publish_plan_fixture f;

    // lei_hierarchy carries four optional members and one always-included one, so
    // a plan that opted in to nothing has something to leave out.
    const auto resp = f.plan("lei_hierarchy");
    REQUIRE(resp.success);

    const auto optional = std::count_if(
        resp.entries.begin(), resp.entries.end(), [](const auto& entry) { return entry.optional; });
    REQUIRE(optional > 0);

    for (const auto& entry : resp.entries) {
        if (entry.optional)
            CHECK_FALSE(entry.in_run);
        // Zero is the absence of a place, not the first place: a row that claimed
        // one would read as a step that never runs.
        if (!entry.in_run)
            CHECK(entry.position == 0);
    }
}

TEST_CASE("an optional member runs only when the caller opts in to it", "[messaging][plan]") {
    bundle_publish_plan_fixture f;
    const auto before = f.plan("lei_hierarchy");
    REQUIRE(before.success);

    const auto optional = std::find_if(before.entries.begin(),
                                       before.entries.end(),
                                       [](const auto& entry) { return entry.optional; });
    REQUIRE(optional != before.entries.end());
    const auto code = optional->dataset_code;
    CHECK_FALSE(optional->in_run);

    const auto after = f.plan("lei_hierarchy", {code});
    REQUIRE(after.success);

    // The member opted in to is in the run; every other optional member is not,
    // because opting in to one is not opting in to the rest.
    for (const auto& entry : after.entries) {
        if (entry.dataset_code == code) {
            CHECK(entry.in_run);
            CHECK(entry.position > 0);
        } else if (entry.optional) {
            CHECK_FALSE(entry.in_run);
        }
    }

    // The positions count the run's own steps: a member nobody opted in to is
    // not a step, so it takes no number and leaves no gap behind it.
    const auto run = in_the_run(after);
    REQUIRE_FALSE(run.empty());
    int expected = 1;
    for (const auto* entry : run) {
        CHECK(entry->position == expected);
        ++expected;
    }
}

TEST_CASE("a bundle that does not exist is named, not planned", "[messaging][plan]") {
    bundle_publish_plan_fixture f;
    const auto resp = f.plan("no_such_bundle_at_all");

    CHECK_FALSE(resp.success);
    CHECK(resp.error_message == "No such bundle: no_such_bundle_at_all");
    CHECK(resp.entries.empty());
}

TEST_CASE("the plan refuses a bundle that names a dataset nothing answers", "[messaging][plan]") {
    bundle_publish_plan_fixture f;

    // The bundle is its own, so the member it carries cannot disturb the seeded
    // ones, and the code it names answers no dataset row at all.
    const std::string bundle_code("plan_dangling_member_test");
    const std::string missing_code("no_such_dataset_at_all");
    auto ctx = f.db.context();
    ores::database::query_builder::execute_parameterized_multi_column_query(
        ctx,
        "SELECT ores_dq_dataset_bundles_upsert_fn($1::uuid, $2, $3, 'tenant', $4)",
        {f.db.tenant_id().to_string(), bundle_code, "Plan dangling member test", "test bundle"},
        plan_sql_lg(),
        "Creating a bundle");
    ores::database::query_builder::execute_parameterized_multi_column_query(
        ctx,
        "SELECT ores_dq_dataset_bundle_members_upsert_fn($1::uuid, $2, $3,"
        " $4::integer, $5::boolean)",
        {f.db.tenant_id().to_string(), bundle_code, missing_code, "0", "false"},
        plan_sql_lg(),
        "Creating a bundle member that names no dataset");

    // The publish refuses this bundle before it dispatches anything, so a plan
    // that drew the run would promise a workflow that cannot start. It states
    // the publish's own sentence instead.
    const auto resp = f.plan(bundle_code);
    CHECK_FALSE(resp.success);
    CHECK(resp.error_message ==
          "Bundle " + bundle_code + " names a dataset that does not exist: " + missing_code);
    CHECK(resp.entries.empty());
}
