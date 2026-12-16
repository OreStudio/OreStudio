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
#ifndef ORES_REPORTING_API_WORKFLOW_COMPOSITE_REPORT_WORKFLOW_HPP
#define ORES_REPORTING_API_WORKFLOW_COMPOSITE_REPORT_WORKFLOW_HPP

#include "ores.reporting.api/messaging/composite_operations_protocol.hpp"
#include "ores.reporting.api/workflow/report_execution_workflow.hpp"
#include <chrono>
#include <string>
#include <string_view>
#include <vector>

namespace ores::reporting::workflow {

/**
 * @brief The workflow type that runs a composite report: a report composed of member reports.
 */
constexpr std::string_view composite_report_workflow_type = "composite_report_workflow";

/**
 * @brief How a composite reads a member.
 *
 * A launched member is run as a child of the composite. A latest member is not
 * run: the composite reads the newest finished run of its definition, within
 * the member's maximum age.
 */
constexpr std::string_view member_mode_launch = "launch";
constexpr std::string_view member_mode_latest = "latest";

/**
 * @brief The diff group type and the two roles it combines.
 *
 * A diff compares a candidate run with a baseline run of one report; its output
 * is a comparison, read on demand, and not a run's results.
 */
constexpr std::string_view group_type_diff = "diff";
constexpr std::string_view role_baseline = "baseline";
constexpr std::string_view role_candidate = "candidate";

/**
 * @brief What the wait adds to the longest member chain.
 *
 * The wait budgets more than the chains it waits for, so a child's own deadline
 * is what fails first and the composite fails with that child's reason rather
 * than its own patience running out. One data step's budget covers the launch
 * of the children and the answer of the last one.
 */
inline constexpr std::chrono::seconds await_margin = data_step_timeout;

namespace detail {

/**
 * @brief The members a composite step left, read from its result.
 */
[[nodiscard]] inline std::vector<ores::reporting::messaging::composite_member_run>
members_of(const workflow_step_results& results, std::string_view step, std::string_view consumer) {
    return require_step_result<ores::reporting::messaging::composite_members_result>(
               results, step, consumer)
        .members;
}

/**
 * @brief A composite step: its command, its budget and its compensation.
 *
 * Every step of a composite fails the composite when the run rolls back. The
 * children are ordinary runs and are not touched: each finishes, or fails, on
 * its own account.
 */
template <typename Request>
[[nodiscard]] inline workflow_step_def make_composite_step(
    std::string name,
    std::string description,
    std::chrono::seconds timeout,
    std::vector<std::string> consumes,
    domain::run_phase phase,
    std::function<std::string(const ores::reporting::messaging::report_execution_request&,
                              const workflow_step_results&)> build) {
    using namespace ores::reporting::messaging;
    workflow_step_def s;
    s.name = std::move(name);
    s.description = std::move(description);
    s.command_subject = std::string(Request::nats_subject);
    s.timeout = timeout;
    s.compensation_subject = std::string(fail_report_request::nats_subject);
    s.consumes = std::move(consumes);
    s.build_command = [name = s.name,
                       build = std::move(build)](const std::string& request_json,
                                                 const workflow_step_results& prev) -> std::string {
        return build(require_run_request(request_json, name), prev);
    };
    s.build_compensation = [phase](const std::string& cmd_json,
                                   const std::string&,
                                   const std::string& failure) -> std::string {
        return fail_report_from<Request>(cmd_json, failure, phase);
    };
    return s;
}

}

/**
 * @brief The chain a composite run executes, as a pure function of its request.
 *
 * resolve_members, launch_members, await_members, combine_members, finalise.
 * The wait's deadline is the one the trigger stated when it admitted the run,
 * because only the trigger reads the members' chains; a request that states
 * none is refused before a step is dispatched.
 */
[[nodiscard]] inline std::vector<ores::workflow::service::workflow_step_def>
build_composite_steps(const ores::reporting::messaging::report_execution_request& req) {
    using namespace ores::reporting::messaging;
    using detail::make_composite_step;
    using detail::members_of;
    using ores::workflow::service::workflow_step_results;

    if (req.await_budget_seconds <= 0)
        throw std::runtime_error("composite_report_workflow: the run states no budget for the "
                                 "wait on its members");

    std::vector<ores::workflow::service::workflow_step_def> steps;
    steps.push_back(make_composite_step<resolve_members_request>(
        "resolve_members",
        "Read the members, resolve each launched member's engine and cut, and find each "
        "latest member's run.",
        data_step_timeout,
        {},
        domain::run_phase::preprocess,
        [](const report_execution_request& r, const workflow_step_results&) {
            return ores::utility::codec::json::write(
                resolve_members_request{.report_instance_id = r.report_instance_id,
                                        .tenant_id = r.tenant_id,
                                        .correlation_id = r.correlation_id,
                                        .definition_id = r.definition_id});
        }));
    steps.push_back(make_composite_step<launch_members_request>(
        "launch_members",
        "Start one child run per launched member.",
        data_step_timeout,
        {"resolve_members"},
        domain::run_phase::preprocess,
        [](const report_execution_request& r, const workflow_step_results& prev) {
            return ores::utility::codec::json::write(launch_members_request{
                .report_instance_id = r.report_instance_id,
                .tenant_id = r.tenant_id,
                .correlation_id = r.correlation_id,
                .kind = r.kind.value_or(std::string(instance_kind_production)),
                .members = members_of(prev, "resolve_members", "launch_members")});
        }));
    steps.push_back(make_composite_step<await_members_request>(
        "await_members",
        "Wait until every child run is terminal.",
        std::chrono::seconds(req.await_budget_seconds),
        {"launch_members"},
        domain::run_phase::engine,
        [](const report_execution_request& r, const workflow_step_results& prev) {
            return ores::utility::codec::json::write(await_members_request{
                .report_instance_id = r.report_instance_id,
                .tenant_id = r.tenant_id,
                .correlation_id = r.correlation_id,
                .members = members_of(prev, "launch_members", "await_members")});
        }));
    steps.push_back(make_composite_step<combine_members_request>(
        "combine_members",
        "Combine the members' runs by the composite's group type.",
        data_step_timeout,
        {"launch_members", "await_members"},
        domain::run_phase::postprocess,
        [](const report_execution_request& r, const workflow_step_results& prev) {
            return ores::utility::codec::json::write(combine_members_request{
                .report_instance_id = r.report_instance_id,
                .tenant_id = r.tenant_id,
                .correlation_id = r.correlation_id,
                .definition_id = r.definition_id,
                .members = members_of(prev, "launch_members", "combine_members")});
        }));
    steps.push_back(detail::make_finalise("combine_members"));
    return steps;
}

/**
 * @brief Registers the composite_report_workflow definition.
 */
inline void
register_composite_report_workflow(ores::workflow::service::workflow_registry& registry) {
    using namespace ores::workflow::service;

    workflow_definition def;
    def.type_name = std::string(composite_report_workflow_type);
    def.description = "Runs a composite report: resolves its members, runs each launched "
                      "member as a child run, waits for them, and combines their runs by "
                      "the composite's group type.";
    def.build_steps = [](const std::string& request_json,
                         const std::string& /*tenant_id*/,
                         const std::string& /*correlation_id*/) -> std::vector<workflow_step_def> {
        return build_composite_steps(detail::require_run_request(request_json, "build_steps"));
    };
    registry.register_definition(std::move(def));
}

}

#endif
