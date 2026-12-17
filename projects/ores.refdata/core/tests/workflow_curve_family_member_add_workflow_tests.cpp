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

#include "ores.refdata.api/workflow/curve_family_member_add_workflow.hpp"
#include "ores.utility/codec/struct_codec.hpp"
#include "ores.workflow.api/service/workflow_registry.hpp"
#include <catch2/catch_test_macros.hpp>
#include <string>
#include <vector>

namespace {

using ores::refdata::workflow::curve_family_member_add_request;
using ores::workflow::service::failure_policy;
using ores::workflow::service::workflow_registry;

const ores::workflow::service::workflow_definition*
member_add_registered(workflow_registry& registry) {
    ores::refdata::workflow::register_curve_family_member_add_workflow(registry);
    return registry.find(
        std::string(ores::refdata::workflow::curve_family_member_add_workflow_type));
}

std::string member_add_json(std::string config_id) {
    curve_family_member_add_request r;
    r.tenant_id = "t";
    r.party_id = "p";
    r.anchor_config_id = "anchor";
    r.source_config_id = "source";
    r.config_id = std::move(config_id);
    r.output_series_id = "series";
    r.name = "USD-LIBOR-3M-UNSECURED";
    return ores::utility::codec::object::write_json(r);
}

}

TEST_CASE("the_member_add_workflow_writes_the_series_then_the_blueprint",
          "[curve_family_member_add][workflow]") {
    workflow_registry registry;
    const auto* def = member_add_registered(registry);
    REQUIRE(def != nullptr);
    CHECK(def->on_failure == failure_policy::stop);

    const auto steps = def->build_steps(member_add_json("new"), "tenant", "corr");

    REQUIRE(steps.size() == 2);
    CHECK(steps[0].name == "series");
    CHECK(steps[0].command_subject == "marketdata.v1.steps.create_curve_member_series");
    CHECK(steps[0].consumes.empty());
    CHECK(steps[1].name == "member");
    CHECK(steps[1].command_subject == "refdata.v1.steps.write_curve_family_member");
    CHECK(steps[1].consumes == std::vector<std::string>{"series"});
    for (const auto& s : steps) {
        CHECK(s.timeout.count() > 0);
        CHECK(s.compensation_subject.empty());
        const auto command = s.build_command("", {});
        CHECK(command.find("USD-LIBOR-3M-UNSECURED") != std::string::npos);
        CHECK(command.find("\"config_id\":\"new\"") != std::string::npos);
    }
}

TEST_CASE("a_member_add_that_fixes_no_identifiers_builds_no_steps",
          "[curve_family_member_add][workflow]") {
    workflow_registry registry;
    const auto* def = member_add_registered(registry);
    REQUIRE(def != nullptr);

    CHECK(def->build_steps(member_add_json(""), "tenant", "corr").empty());
    CHECK(def->build_steps("not json", "tenant", "corr").empty());
}
