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
#include "ores.testing/handler_test_support.hpp"
#include "ores.testing/nats_options_helper.hpp"
#include "ores.testing/scoped_database_helper.hpp"
#include "ores.utility/uuid/tenant_id.hpp"
#include "ores.variability.core/messaging/operations_handler.hpp"
#include "ores.variability.core/service/system_settings_service.hpp"
#include <boost/uuid/random_generator.hpp>
#include <boost/uuid/uuid_io.hpp>
#include <catch2/catch_test_macros.hpp>
#include <memory>
#include <optional>
#include <string>
#include <utility>
#include <vector>

namespace ores::variability::tests::system_wide_setting {

namespace {

using ores::testing::decode_reply;
using ores::testing::request;
using ores::utility::domain::outcome;
using ores::utility::uuid::tenant_id;
using namespace ores::variability::messaging;

const std::string set_subject = "ores.test.variability.set_system_setting";
const std::string get_subject = "ores.test.variability.get_system_wide_setting";
const std::string device = "reporting.device";
const std::vector<std::string> may_write = {"variability::system_settings:read",
                                            "variability::system_settings:write"};

struct fixture {
    ores::testing::scoped_database_helper db;
    ores::nats::service::client nats;
    ores::testing::handler_test_keys keys;
    std::vector<ores::nats::service::subscription> subs;

    fixture()
        : nats(ores::testing::make_nats_options()) {
        nats.connect();
        REQUIRE(nats.is_connected());
        auto ops = std::make_shared<operations_handler>(
            nats, db.context(), std::optional(keys.verifier()));
        subs.push_back(nats.queue_subscribe(
            set_subject, "ores.test", [ops](auto m) { ops->set_system_setting(std::move(m)); }));
        subs.push_back(nats.queue_subscribe(
            get_subject, "ores.test", [ops](auto m) { ops->get_setting(std::move(m)); }));
    }

    outcome set(const std::string& tenant,
                const std::string& name,
                const std::string& value,
                const std::vector<std::string>& permissions) {
        const auto token = keys.token(tenant, boost::uuids::uuid{}, permissions);
        const auto reply = decode_reply<set_system_setting_response>(
            request(nats, set_subject, token, set_system_setting_request{name, value}));
        REQUIRE(reply);
        return reply->result.outcome;
    }

    /// The value a session of the test's own tenant reads, empty when there is none.
    std::string value_seen_by_tenant() {
        const auto token = keys.token(db.tenant_id().to_string(), boost::uuids::uuid{}, may_write);
        const auto reply = decode_reply<get_setting_response>(
            request(nats, get_subject, token, get_setting_request{device}));
        REQUIRE(reply);
        return reply->value;
    }
};

}

TEST_CASE("a_tenant_may_not_switch_a_setting_of_the_system", "[variability][system_wide]") {
    fixture f;
    const auto before = f.value_seen_by_tenant();

    CHECK(f.set(f.db.tenant_id().to_string(), device, "gpu_double", may_write) == outcome::denied);
    CHECK(f.value_seen_by_tenant() == before);
}

TEST_CASE("a_switch_needs_the_permission_to_write_settings", "[variability][system_wide]") {
    fixture f;
    CHECK(f.set(tenant_id::system().to_string(),
                device,
                "gpu_double",
                {"variability::system_settings:read"}) == outcome::denied);
}

TEST_CASE("only_a_setting_of_the_whole_system_is_switched", "[variability][system_wide]") {
    fixture f;
    const auto system = tenant_id::system().to_string();
    CHECK(f.set(system, "no.such.setting", "1", may_write) == outcome::invalid);
    CHECK(f.set(system, "system.user_signups", "true", may_write) == outcome::invalid);
}

TEST_CASE("a_tenant_never_reads_a_row_of_its_own_for_a_setting_of_the_system",
          "[variability][system_wide]") {
    fixture f;
    const auto before = f.value_seen_by_tenant();
    const std::string own = before == "gpu_double" ? "gpu_single" : "gpu_double";
    ores::variability::service::system_settings_service(f.db.context(),
                                                        f.db.tenant_id().to_string())
        .set_value(device, own, f.db.db_user(), "system.new_record", "A row of the tenant");

    CHECK(f.value_seen_by_tenant() == before);
}

}
