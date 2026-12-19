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
#include "ores.refdata.core/repository/party_repository.hpp"
#include "ores.testing/handler_test_support.hpp"
#include "ores.testing/nats_options_helper.hpp"
#include "ores.testing/scoped_database_helper.hpp"
#include "ores.variability.core/messaging/operations_handler.hpp"
#include "ores.variability.core/repository/system_setting_repository.hpp"
#include "ores.variability.core/service/system_settings_service.hpp"
#include <boost/uuid/random_generator.hpp>
#include <boost/uuid/uuid_io.hpp>
#include <catch2/catch_test_macros.hpp>
#include <memory>
#include <optional>
#include <stdexcept>
#include <string>
#include <utility>
#include <vector>

namespace ores::variability::tests::party_setting {

namespace {

using ores::testing::decode_reply;
using ores::testing::request;
using ores::utility::domain::outcome;
using namespace ores::variability::messaging;

const std::string set_subject = "ores.test.variability.set_party_setting";
const std::string get_subject = "ores.test.variability.get_setting";
const std::string device = "reporting.device";
const std::vector<std::string> may_write = {"variability::system_settings:read",
                                            "variability::system_settings:write"};

boost::uuids::uuid system_party(ores::testing::scoped_database_helper& h) {
    for (const auto& p : ores::refdata::repository::party_repository().read_latest(h.context()))
        if (p.tenant_id == h.tenant_id() && p.party_category == "System")
            return p.id;
    throw std::runtime_error("the test tenant has no system party");
}

struct fixture {
    ores::testing::scoped_database_helper db;
    ores::nats::service::client nats;
    ores::testing::handler_test_keys keys;
    std::vector<ores::nats::service::subscription> subs;
    boost::uuids::uuid party;

    fixture()
        : nats(ores::testing::make_nats_options()) {
        nats.connect();
        REQUIRE(nats.is_connected());
        party = system_party(db);
        auto ops = std::make_shared<operations_handler>(
            nats, db.context(), std::optional(keys.verifier()));
        subs.push_back(nats.queue_subscribe(
            set_subject, "ores.test", [ops](auto m) { ops->set_party_setting(std::move(m)); }));
        subs.push_back(nats.queue_subscribe(
            get_subject, "ores.test", [ops](auto m) { ops->get_setting(std::move(m)); }));
    }

    outcome set(const std::string& name,
                const boost::uuids::uuid& target,
                const std::string& value,
                const std::vector<std::string>& permissions) {
        const auto token = keys.token(db.tenant_id().to_string(), party, permissions);
        const auto reply = decode_reply<set_party_setting_response>(
            request(nats, set_subject, token, set_party_setting_request{name, target, value}));
        REQUIRE(reply);
        return reply->result.outcome;
    }

    std::string value_of(const boost::uuids::uuid& target) {
        const auto token = keys.token(db.tenant_id().to_string(), party, may_write);
        const auto reply = decode_reply<get_setting_response>(
            request(nats,
                    get_subject,
                    token,
                    get_setting_request{device, boost::uuids::to_string(target)}));
        REQUIRE(reply);
        return reply->value;
    }

    std::string reason_of(const boost::uuids::uuid& target) {
        ores::variability::repository::system_setting_repository repo;
        for (const auto& row : repo.read_latest_by_name(db.context(), device))
            if (row.party_id == target)
                return row.change_reason_code;
        return {};
    }
};

}

TEST_CASE("a_second_switch_replaces_the_first", "[variability][party_setting]") {
    fixture f;
    CHECK(f.set(device, f.party, "gpu_single", may_write) == outcome::ok);
    CHECK(f.value_of(f.party) == "gpu_single");
    CHECK(f.reason_of(f.party) == "system.new_record");
    CHECK(f.set(device, f.party, "gpu_double", may_write) == outcome::ok);
    CHECK(f.value_of(f.party) == "gpu_double");
    CHECK(f.reason_of(f.party) == "common.non_material_update");

    ores::variability::service::system_settings_service settings(
        f.db.context(), f.db.tenant_id().to_string(), boost::uuids::to_string(f.party));
    int rows = 0;
    for (const auto& row : settings.get_all())
        if (row.name == device) {
            ++rows;
            CHECK_FALSE(row.id.is_nil());
        }
    CHECK(rows == 1);
}

TEST_CASE("a_party_outside_the_sessions_reach_is_not_switched", "[variability][party_setting]") {
    fixture f;
    CHECK(f.set(device, boost::uuids::random_generator()(), "gpu_single", may_write) ==
          outcome::denied);
}

TEST_CASE("a_switch_needs_the_permission_to_write_settings", "[variability][party_setting]") {
    fixture f;
    CHECK(f.set(device, f.party, "gpu_single", {"variability::system_settings:read"}) ==
          outcome::denied);
}

TEST_CASE("a_setting_that_is_not_registered_is_refused", "[variability][party_setting]") {
    fixture f;
    CHECK(f.set("no.such.setting", f.party, "1", may_write) == outcome::failed);
}

}
