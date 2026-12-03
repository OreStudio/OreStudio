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
 * The dataset preview verb, driven through the handler.
 *
 * A preview answers the four facts that decide whether one dataset can publish,
 * and the level that decides the tenant. Three facts pin it: the facts are the
 * ones the roster states for a member, the level comes from the bundle that
 * carries the dataset, and a code that names nothing is refused by name rather
 * than answered with an empty preview.
 */
#include "ores.dq.api/messaging/dataset_preview_protocol.hpp"
#include "ores.dq.core/messaging/preview_handler.hpp"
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

const std::string preview_subject("ores.test.dq.dataset_preview.");
const std::string preview_method("dataset_preview");

/**
 * @brief The preview handler on a subject of its own, over the test tenant.
 */
struct dataset_preview_fixture {
    ores::testing::scoped_database_helper db;
    ores::nats::service::client nats;
    ores::testing::handler_test_keys keys;
    std::vector<ores::nats::service::subscription> subs;

    dataset_preview_fixture()
        : nats(ores::testing::make_nats_options()) {
        nats.connect();
        REQUIRE(nats.is_connected());
        subs.push_back(nats.queue_subscribe(
            preview_subject + preview_method, "ores.test", [this](ores::nats::message m) {
                ores::dq::messaging::preview_handler(
                    nats, db.context(), std::optional(keys.verifier()))
                    .dataset_preview(std::move(m));
            }));
    }

    /** Asks what publishing @p dataset_code would do, as a caller who may read. */
    ores::dq::messaging::dataset_preview_response preview(const std::string& dataset_code,
                                                          std::vector<std::string> permissions = {
                                                              "dq::datasets:read"}) {
        const auto token = keys.token_without_party(db.tenant_id().to_string(), permissions);
        ores::dq::messaging::dataset_preview_request req;
        req.dataset_code = dataset_code;
        const auto reply =
            ores::testing::request(nats, preview_subject + preview_method, token, req);
        const auto decoded =
            ores::testing::decode_reply<ores::dq::messaging::dataset_preview_response>(reply);
        REQUIRE(decoded);
        return *decoded;
    }
};

} // namespace

TEST_CASE("the preview states the readiness facts and the level of one dataset",
          "[messaging][preview]") {
    dataset_preview_fixture f;

    // The seeded world catalogue carries datasets that can publish, so the first
    // member of it answers the ready case rather than a refusal.
    ores::dq::service::publish_service svc(f.db.context());
    const auto world = svc.list_bundle_members("world");
    REQUIRE_FALSE(world.empty());

    const auto& member = world.front();
    const auto resp = f.preview(member.dataset_code);

    REQUIRE(resp.success);
    CHECK(resp.error_message.empty());
    CHECK(resp.dataset_code == member.dataset_code);
    CHECK(resp.dataset_name == member.dataset_name);
    CHECK(resp.artefact_type == member.artefact_type);
    CHECK(resp.artefact_table == member.artefact_table);
    CHECK(resp.target_subject == member.target_subject);
    CHECK(resp.has_dataset == member.has_dataset);
    CHECK(resp.has_artefact_type == member.has_artefact_type);
    CHECK(resp.staged_count == member.staged_count);
    CHECK(resp.is_publishable == member.is_publishable);

    // The level is the carrying bundle's, because a dataset has none of its own.
    CHECK(resp.bundle_code == "world");
    CHECK(resp.level == "world");
    // A world dataset writes into the system tenant, so the test tenant is not
    // admitted to publish it.
    CHECK_FALSE(resp.caller_may_publish);
}

TEST_CASE("the preview refuses a code that names no dataset", "[messaging][preview]") {
    dataset_preview_fixture f;

    // The code names neither a dataset row nor a bundle member, so there is
    // nothing to preview. It is its own code, so no other suite's fixture can
    // plant a member that answers it: a code a member names is a previewable
    // dataset whose "no dataset" reason is stated, not refused.
    const std::string missing("preview_refuses_this_code");
    const auto resp = f.preview(missing);

    CHECK_FALSE(resp.success);
    CHECK(resp.error_message == "No such dataset: " + missing);
    CHECK(resp.dataset_code == missing);
    CHECK(resp.staged_count == 0);
}

TEST_CASE("the preview asks for the read and not the write", "[messaging][preview]") {
    dataset_preview_fixture f;

    ores::dq::service::publish_service svc(f.db.context());
    const auto world = svc.list_bundle_members("world");
    REQUIRE_FALSE(world.empty());

    // A caller holding the write and not the read is refused, and the refusal is
    // an error reply rather than a preview that says it failed.
    const auto token =
        f.keys.token_without_party(f.db.tenant_id().to_string(), {"dq::datasets:write"});
    ores::dq::messaging::dataset_preview_request req;
    req.dataset_code = world.front().dataset_code;
    const auto reply = ores::testing::request(f.nats, preview_subject + preview_method, token, req);

    REQUIRE(reply.headers.contains(std::string(ores::nats::headers::x_error)));
    CHECK(reply.headers.at(std::string(ores::nats::headers::x_error)) == "forbidden");
}

TEST_CASE("a dataset carried at two levels answers the more restrictive one",
          "[messaging][preview]") {
    dataset_preview_fixture f;

    // The seeded refdata.conventions is a member of a tenant bundle and of a
    // platform one. The lowest bundle code is the tenant bundle, so a preview that
    // took the first carrier would answer "tenant" and admit a tenant to publish
    // platform data; the most restrictive level is the one the store states.
    ores::dq::service::publish_service svc(f.db.context());
    const auto level = svc.dataset_level("refdata.conventions");

    REQUIRE(level.has_dataset);
    // The platform level is the answer whether or not the row also lives in the
    // system tenant, which is a second reason the dataset is not a tenant's to
    // publish rather than a competing one.
    CHECK(level.level == "platform");
    CHECK(level.shared);

    const auto resp = f.preview("refdata.conventions");
    REQUIRE(resp.success);
    CHECK(resp.level == "platform");
    CHECK_FALSE(resp.caller_may_publish);
}

TEST_CASE("a dataset no bundle carries is shared when the system tenant holds it",
          "[messaging][preview]") {
    dataset_preview_fixture f;

    // The world catalogue seeds datasets that no bundle lists. They have no level
    // of their own, so the only thing that keeps them out of a tenant is the tenant
    // that holds them; reading no level must not read as permission.
    ores::dq::service::publish_service svc(f.db.context());
    const auto level = svc.dataset_level("gleif.lei_bic");

    REQUIRE(level.has_dataset);
    CHECK(level.level.empty());
    CHECK(level.in_system_tenant);
    CHECK(level.shared);

    const auto resp = f.preview("gleif.lei_bic");
    REQUIRE(resp.success);
    CHECK(resp.bundle_code.empty());
    CHECK(resp.level.empty());
    CHECK_FALSE(resp.caller_may_publish);
}
