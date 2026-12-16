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
#include "ores.reporting.api/messaging/composite_operations_protocol.hpp"
#include "ores.reporting.api/messaging/report_operations_protocol.hpp"
#include "ores.reporting.api/workflow/composite_report_workflow.hpp"
#include "ores.utility/codec/json_codec.hpp"
#include "ores.workflow.api/service/workflow_definition.hpp"
#include "ores.workflow.api/service/workflow_registry.hpp"
#include <catch2/catch_test_macros.hpp>
#include <chrono>
#include <stdexcept>
#include <string>
#include <vector>

namespace {

namespace wf = ores::reporting::workflow;
namespace msg = ores::reporting::messaging;
namespace svc = ores::workflow::service;

std::string composite_request(int await_budget_seconds, std::string kind = "production") {
    const msg::report_execution_request req{.report_instance_id = "composite",
                                            .definition_id = "definition",
                                            .tenant_id = "tenant",
                                            .correlation_id = "corr",
                                            .pre_processing = "execute",
                                            .post_processing = "execute",
                                            .kind = std::move(kind),
                                            .await_budget_seconds = await_budget_seconds};
    return ores::utility::codec::json::write(req);
}

std::vector<svc::workflow_step_def> composite_steps(const std::string& request_json) {
    svc::workflow_registry registry;
    wf::register_composite_report_workflow(registry);
    const auto* def = registry.find("composite_report_workflow");
    REQUIRE(def != nullptr);
    return def->build_steps(request_json, "tenant", "corr");
}

const svc::workflow_step_def& composite_step_named(const std::vector<svc::workflow_step_def>& steps,
                                                   const std::string& name) {
    for (const auto& s : steps)
        if (s.name == name)
            return s;
    FAIL("no step named " << name);
    throw std::logic_error("unreachable");
}

std::string composite_members_json(std::vector<msg::composite_member_run> members) {
    return ores::utility::codec::json::write(msg::composite_members_result{
        .success = true, .message = "", .members = std::move(members)});
}

msg::composite_member_run composite_member(std::string role, std::string run) {
    return msg::composite_member_run{.member_role = std::move(role),
                                     .definition_id = "member-" + run,
                                     .definition_name = "Member " + run,
                                     .mode = "launch",
                                     .report_instance_id = std::move(run)};
}

}

TEST_CASE("a composite run resolves, launches, waits, combines and finalises",
          "[workflow][reporting][composite]") {
    const auto steps = composite_steps(composite_request(7200));

    std::vector<std::string> names;
    for (const auto& s : steps)
        names.push_back(s.name);
    CHECK(names ==
          std::vector<std::string>{
              "resolve_members", "launch_members", "await_members", "combine_members", "finalise"});
    CHECK(composite_step_named(steps, "launch_members").consumes ==
          std::vector<std::string>{"resolve_members"});
    CHECK(composite_step_named(steps, "await_members").consumes ==
          std::vector<std::string>{"launch_members"});
    CHECK(composite_step_named(steps, "combine_members").consumes ==
          std::vector<std::string>{"launch_members", "await_members"});
    CHECK(composite_step_named(steps, "finalise").consumes ==
          std::vector<std::string>{"combine_members"});
}

TEST_CASE("the wait's deadline is the budget the trigger stated",
          "[workflow][reporting][composite]") {
    const auto steps = composite_steps(composite_request(7200));
    CHECK(composite_step_named(steps, "await_members").timeout == std::chrono::seconds(7200));
}

TEST_CASE("a composite run that states no budget for its wait is refused before it starts",
          "[workflow][reporting][composite]") {
    CHECK_THROWS_AS(composite_steps(composite_request(0)), std::runtime_error);
}

TEST_CASE("every composite step fails the composite when the run rolls back",
          "[workflow][reporting][composite]") {
    for (const auto& s : composite_steps(composite_request(7200)))
        CHECK(s.compensation_subject == msg::fail_report_request::nats_subject);
}

TEST_CASE("the launch carries the composite's kind and the members the resolve step left",
          "[workflow][reporting][composite]") {
    const auto steps = composite_steps(composite_request(7200, "package"));
    const svc::workflow_step_results prev{
        {"resolve_members",
         composite_members_json(
             {composite_member("baseline", "b"), composite_member("candidate", "c")})}};

    const auto command = ores::utility::codec::json::try_read<msg::launch_members_request>(
        composite_step_named(steps, "launch_members")
            .build_command(composite_request(7200, "package"), prev));
    REQUIRE(command);
    CHECK(command->kind == "package");
    REQUIRE(command->members.size() == 2);
    CHECK(command->members[0].member_role == "baseline");
    CHECK(command->members[1].member_role == "candidate");
}

TEST_CASE("the combination reads the members the launch step started",
          "[workflow][reporting][composite]") {
    const auto steps = composite_steps(composite_request(7200));
    const svc::workflow_step_results prev{
        {"launch_members",
         composite_members_json(
             {composite_member("baseline", "b"), composite_member("candidate", "c")})},
        {"await_members", composite_members_json({})}};

    const auto command = ores::utility::codec::json::try_read<msg::combine_members_request>(
        composite_step_named(steps, "combine_members")
            .build_command(composite_request(7200), prev));
    REQUIRE(command);
    CHECK(command->definition_id == "definition");
    REQUIRE(command->members.size() == 2);
    CHECK(command->members[1].report_instance_id == "c");
}

TEST_CASE("a member chain's budget is the sum of its step deadlines",
          "[workflow][reporting][composite]") {
    msg::report_execution_request req{.pre_processing = "execute", .post_processing = "execute"};
    const auto steps = wf::build_report_execution_steps(req);
    std::chrono::seconds sum{0};
    for (const auto& s : steps)
        sum += s.timeout;
    CHECK(wf::chain_budget(steps) == sum);
    CHECK(wf::chain_budget(steps) > wf::compute_step_timeout);
}
