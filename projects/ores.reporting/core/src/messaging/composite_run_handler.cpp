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
#include "ores.reporting.core/messaging/composite_run_handler.hpp"
#include "ores.database/service/tenant_context.hpp"
#include "ores.reporting.api/messaging/composite_operations_protocol.hpp"
#include "ores.reporting.api/messaging/report_instance_protocol.hpp"
#include "ores.reporting.api/messaging/report_operations_protocol.hpp"
#include "ores.reporting.api/workflow/composite_report_workflow.hpp"
#include "ores.reporting.core/repository/composite_await_repository.hpp"
#include "ores.reporting.core/repository/cut_repository.hpp"
#include "ores.reporting.core/repository/report_instance_repository.hpp"
#include "ores.reporting.core/repository/report_member_repository.hpp"
#include "ores.reporting.core/service/composite_await_service.hpp"
#include "ores.reporting.core/service/cut_take_plan.hpp"
#include "ores.reporting.core/service/nats_call.hpp"
#include "ores.reporting.core/service/report_definition_service.hpp"
#include "ores.reporting.core/service/report_instance_service.hpp"
#include "ores.reporting.core/service/report_type_service.hpp"
#include "ores.reporting.core/service/run_comparison_service.hpp"
#include "ores.reporting.core/service/run_engine.hpp"
#include "ores.reporting.core/service/tenant_service_session.hpp"
#include "ores.service/messaging/workflow_helpers.hpp"
#include "ores.utility/codec/json_codec.hpp"
#include <boost/uuid/random_generator.hpp>
#include <boost/uuid/string_generator.hpp>
#include <boost/uuid/uuid_io.hpp>
#include <algorithm>
#include <format>
#include <map>
#include <ranges>

namespace ores::reporting::messaging {

using namespace ores::logging;
using namespace ores::service::messaging;

namespace {

constexpr std::uint32_t composite_latest_run_page = 200;

template <typename Request>
std::optional<Request> read_composite_command(const ores::nats::message& msg) {
    const std::string_view sv(reinterpret_cast<const char*>(msg.data.data()), msg.data.size());
    return ores::utility::codec::json::try_read<Request>(sv);
}

std::vector<std::string> composite_roles_of(const std::string& member_roles) {
    std::vector<std::string> out;
    for (auto part : member_roles | std::views::split(',')) {
        std::string role(part.begin(), part.end());
        const auto first = role.find_first_not_of(' ');
        const auto last = role.find_last_not_of(' ');
        if (first != std::string::npos)
            out.push_back(role.substr(first, last - first + 1));
    }
    return out;
}

}

composite_run_handler::composite_run_handler(ores::nats::service::client& nats,
                                             const ores::database::context& ctx,
                                             ores::nats::service::nats_client svc_nats,
                                             ores::workflow::service::fsm_state_map instance_states)
    : nats_(nats)
    , ctx_(ctx)
    , svc_nats_(svc_nats)
    , instance_states_(std::move(instance_states)) {}

domain::cut composite_run_handler::cut_for(const ores::database::context& tenant_ctx,
                                           const domain::cut& source,
                                           const std::string& engine_version,
                                           const std::string& composite_id) {
    if (source.engine_version == engine_version)
        return source;

    repository::cut_repository cuts;
    const auto day = service::day_of(source.timepoint);
    const auto same_occasion = cuts.read_for_occasion_in_window(tenant_ctx,
                                                                source.party_id,
                                                                source.kind_code,
                                                                source.scope_code,
                                                                source.business_centre_code,
                                                                day.from,
                                                                day.to);
    if (auto found = service::find_retake(same_occasion, source, engine_version))
        return *found;

    boost::uuids::random_generator rg;
    const auto retake = service::plan_retake(source,
                                             engine_version,
                                             rg(),
                                             service::next_take_ordinal(same_occasion),
                                             tenant_ctx.service_account(),
                                             std::chrono::system_clock::now());
    cuts.write(tenant_ctx, retake);
    ORES_LOG_SEV(lg(), info) << "Retook cut " << boost::uuids::to_string(source.id)
                             << " under engine " << engine_version << " as "
                             << boost::uuids::to_string(retake.id) << " for composite "
                             << composite_id;
    return retake;
}

std::optional<domain::report_instance>
composite_run_handler::latest_run(const ores::database::context& tenant_ctx,
                                  const boost::uuids::uuid& definition_id,
                                  int maximum_age_seconds) {
    report_instances_filter filter;
    filter.definition_id = definition_id;
    repository::report_instance_repository repo;
    const auto oldest =
        std::chrono::system_clock::now() - std::chrono::seconds(maximum_age_seconds);
    const auto completed = instance_states_.require("completed");
    // The store reads in no time order, so every page is read: a newest run on
    // a later page is still the newest.
    std::optional<domain::report_instance> newest;
    for (std::uint32_t offset = 0;; offset += composite_latest_run_page) {
        auto page = repo.read_latest(tenant_ctx, offset, composite_latest_run_page, {}, filter);
        for (auto& run : page) {
            if (run.fsm_state_id != completed || !run.completed_at || *run.completed_at < oldest)
                continue;
            if (!newest || *run.completed_at > *newest->completed_at)
                newest = std::move(run);
        }
        if (page.size() < composite_latest_run_page)
            break;
    }
    return newest;
}

void composite_run_handler::resolve_members(ores::nats::delivery delivery) {
    const auto& msg = delivery.msg();
    auto wf = workflow_step_context::from_message(nats_, msg);
    if (!wf) {
        std::move(delivery).reject();
        return;
    }
    const auto parsed = read_composite_command<resolve_members_request>(msg);
    if (!parsed) {
        wf->fail("Failed to decode resolve_members_request");
        std::move(delivery).commit();
        return;
    }
    const auto& req = *parsed;

    try {
        boost::uuids::string_generator sg;
        const auto tenant_ctx =
            ores::database::service::tenant_context::with_tenant(ctx_, req.tenant_id);
        const auto system_ctx = ores::database::service::tenant_context::with_system_tenant(ctx_);
        service::report_definition_service definitions(tenant_ctx);
        service::report_type_service types(system_ctx);

        const auto composite = definitions.get_definition(sg(req.definition_id));
        if (!composite)
            throw std::runtime_error("The composite definition " + req.definition_id +
                                     " does not exist.");
        const auto composite_type = types.get_type(composite->report_type);
        if (!composite_type)
            throw std::runtime_error(std::format("The composite {} states report type '{}', "
                                                 "which is not seeded.",
                                                 composite->name,
                                                 composite->report_type));
        const auto roles = composite_roles_of(composite_type->member_roles);

        // The composite is running from the moment it reads its members, as a run
        // is from the moment it decides what it may value.
        std::optional<domain::cut> source;
        service::report_instance_service instances(tenant_ctx);
        auto run = instances.get_instance(sg(req.report_instance_id));
        if (!run)
            throw std::runtime_error("Report instance not found: " + req.report_instance_id);
        run->fsm_state_id = instance_states_.require("running");
        instances.save_instance(*run);
        if (run->cut_id) {
            repository::cut_repository cuts;
            const auto found = cuts.read_latest(tenant_ctx, boost::uuids::to_string(*run->cut_id));
            if (!found.empty())
                source = found.front();
        }

        repository::report_member_repository members(tenant_ctx);
        const auto rows = members.read_latest_by_composite_definition(composite->id);
        if (rows.empty())
            throw std::runtime_error(
                std::format("The composite {} names no members.", composite->name));

        composite_members_result result;
        for (const auto& row : rows) {
            const auto member = definitions.get_definition(row.member_definition_id);
            if (!member)
                throw std::runtime_error(
                    std::format("The composite {} names a member {} that does "
                                "not exist.",
                                composite->name,
                                boost::uuids::to_string(row.member_definition_id)));
            // The guard checked the member when it was written; a type changed since is
            // read again here, so the run fails by name rather than combining the wrong thing.
            const auto member_type = types.get_type(member->report_type);
            if (member_type && member_type->output_kind == "comparison")
                throw std::runtime_error(std::format("The member {} is of type {}, whose output is "
                                                     "a comparison.",
                                                     member->name,
                                                     member->report_type));
            if (std::ranges::find(roles, row.member_role) == roles.end())
                throw std::runtime_error(std::format("The member {} fills role {}, which type {} "
                                                     "does not state.",
                                                     member->name,
                                                     row.member_role,
                                                     composite->report_type));

            composite_member_run out{.member_role = row.member_role,
                                     .definition_id = boost::uuids::to_string(member->id),
                                     .definition_name = member->name,
                                     .mode = row.mode};
            if (row.mode == workflow::member_mode_launch) {
                const auto session = service::enter_tenant_as_service(svc_nats_, member->tenant_id);
                if (!session)
                    throw std::runtime_error(session.error());
                const auto engine = service::resolve_run_engine(*session, "", "", *member);
                if (!engine)
                    throw std::runtime_error(std::format(
                        "The member {} has no engine to run: {}", member->name, engine.error()));
                out.app_version_id = boost::uuids::to_string(engine->app_version_id);
                out.engine_version = engine->engine_version;
                wf->record(std::format("{} ({}) runs engine {} ({}) on {}.",
                                       member->name,
                                       row.member_role,
                                       engine->engine_version,
                                       engine->source,
                                       engine->device));
            } else {
                const auto latest = latest_run(tenant_ctx, member->id, row.maximum_age_seconds);
                if (!latest)
                    throw std::runtime_error(
                        std::format("The member {} has no completed run in the "
                                    "last {} seconds.",
                                    member->name,
                                    row.maximum_age_seconds));
                out.report_instance_id = boost::uuids::to_string(latest->id);
                if (latest->app_version_id)
                    out.app_version_id = boost::uuids::to_string(*latest->app_version_id);
                wf->record(std::format(
                    "{} ({}) reads run {}.", member->name, row.member_role, latest->name));
            }
            result.members.push_back(std::move(out));
        }
        // A retake is written only once every member resolved, so a member that
        // refuses the run leaves no cut behind.
        if (source)
            for (auto& member : result.members)
                if (member.mode == workflow::member_mode_launch)
                    member.cut_id = boost::uuids::to_string(
                        cut_for(tenant_ctx, *source, member.engine_version, req.report_instance_id)
                            .id);
        result.success = true;
        result.message =
            std::format("Resolved {} members of {}.", result.members.size(), composite->name);
        wf->complete(ores::utility::codec::json::write(result));
    } catch (const std::exception& e) {
        ORES_LOG_SEV(lg(), error) << "resolve_members failed | instance=" << req.report_instance_id
                                  << ": " << e.what();
        wf->fail(e.what());
    }
    std::move(delivery).commit();
}

void composite_run_handler::launch_members(ores::nats::delivery delivery) {
    const auto& msg = delivery.msg();
    auto wf = workflow_step_context::from_message(nats_, msg);
    if (!wf) {
        std::move(delivery).reject();
        return;
    }
    const auto parsed = read_composite_command<launch_members_request>(msg);
    if (!parsed) {
        wf->fail("Failed to decode launch_members_request");
        std::move(delivery).commit();
        return;
    }
    auto req = *parsed;

    try {
        boost::uuids::string_generator sg;
        const auto tenant_ctx =
            ores::database::service::tenant_context::with_tenant(ctx_, req.tenant_id);
        // A child the composite already started is reused, so a second delivery of this
        // step starts nothing twice.
        const auto existing = service::children_of(tenant_ctx, sg(req.report_instance_id));
        const auto tenant = ores::utility::uuid::tenant_id::from_string(req.tenant_id);
        if (!tenant)
            throw std::runtime_error("The run names no valid tenant: " + req.tenant_id);
        auto session = service::enter_tenant_as_service(svc_nats_, *tenant);
        if (!session)
            throw std::runtime_error(session.error());

        for (auto& member : req.members) {
            if (member.mode != workflow::member_mode_launch)
                continue;
            const auto started = std::ranges::find_if(existing, [&](const auto& child) {
                return child.member_role == member.member_role &&
                       boost::uuids::to_string(child.definition_id) == member.definition_id;
            });
            if (started != existing.end()) {
                member.report_instance_id = boost::uuids::to_string(started->id);
                continue;
            }

            trigger_report_instance_request trigger{.report_definition_id =
                                                        sg(member.definition_id),
                                                    .tenant_id = sg(req.tenant_id),
                                                    .kind = req.kind,
                                                    .app_version_id = member.app_version_id,
                                                    .parent_instance_id = req.report_instance_id,
                                                    .member_role = member.member_role,
                                                    .cut_id = member.cut_id};
            std::string error;
            const auto answer = service::nats_call(*session, trigger, error);
            if (!answer)
                throw std::runtime_error(std::format(
                    "The member {} could not be launched: {}", member.definition_name, error));
            if (answer->report_instance_id.empty())
                throw std::runtime_error(std::format("The member {} was refused: {}",
                                                     member.definition_name,
                                                     answer->result.message));
            member.report_instance_id = answer->report_instance_id;
            wf->record(std::format("Launched {} ({}) as run {}: {}.",
                                   member.definition_name,
                                   member.member_role,
                                   member.report_instance_id,
                                   answer->result.code));
        }

        composite_members_result result;
        result.success = true;
        result.message = "Every launched member has a child run.";
        result.members = std::move(req.members);
        wf->complete(ores::utility::codec::json::write(result));
    } catch (const std::exception& e) {
        ORES_LOG_SEV(lg(), error) << "launch_members failed | instance=" << req.report_instance_id
                                  << ": " << e.what();
        wf->fail(e.what());
    }
    std::move(delivery).commit();
}

void composite_run_handler::await_members(ores::nats::delivery delivery) {
    const auto& msg = delivery.msg();
    auto wf = workflow_step_context::from_message(nats_, msg);
    if (!wf) {
        std::move(delivery).reject();
        return;
    }
    const auto parsed = read_composite_command<await_members_request>(msg);
    if (!parsed) {
        wf->fail("Failed to decode await_members_request");
        std::move(delivery).commit();
        return;
    }
    const auto& req = *parsed;

    try {
        boost::uuids::string_generator sg;
        const auto tenant_ctx =
            ores::database::service::tenant_context::with_tenant(ctx_, req.tenant_id);
        const auto tenant = ores::utility::uuid::tenant_id::from_string(req.tenant_id);
        if (!tenant)
            throw std::runtime_error("The run names no valid tenant: " + req.tenant_id);

        repository::composite_await_repository awaits;
        if (awaits.read_latest(tenant_ctx, req.report_instance_id).empty()) {
            domain::composite_await await;
            await.tenant_id = *tenant;
            await.composite_instance_id = sg(req.report_instance_id);
            await.workflow_step_id = wf->step_id;
            await.workflow_instance_id = wf->instance_id;
            await.created_at = std::chrono::system_clock::now();
            await.modified_by = tenant_ctx.service_account();
            await.performed_by = await.modified_by;
            await.change_reason_code = "system.new_record";
            await.change_commentary =
                "Composite run " + req.report_instance_id + " waits for its children.";
            awaits.write(tenant_ctx, await);
        }
        ORES_LOG_SEV(lg(), info) << "await_members deferred | instance=" << req.report_instance_id
                                 << " step=" << wf->step_id;

        // A child that ended before the wait was recorded moved nothing, so the wait
        // checks once now; every later child's terminal transition checks again.
        service::composite_await_service(nats_, ctx_, instance_states_)
            .check(req.tenant_id, sg(req.report_instance_id));
    } catch (const std::exception& e) {
        ORES_LOG_SEV(lg(), error) << "await_members failed | instance=" << req.report_instance_id
                                  << ": " << e.what();
        wf->fail(e.what());
    }
    std::move(delivery).commit();
}

void composite_run_handler::combine_members(ores::nats::delivery delivery) {
    const auto& msg = delivery.msg();
    auto wf = workflow_step_context::from_message(nats_, msg);
    if (!wf) {
        std::move(delivery).reject();
        return;
    }
    const auto parsed = read_composite_command<combine_members_request>(msg);
    if (!parsed) {
        wf->fail("Failed to decode combine_members_request");
        std::move(delivery).commit();
        return;
    }
    const auto& req = *parsed;

    try {
        boost::uuids::string_generator sg;
        const auto tenant_ctx =
            ores::database::service::tenant_context::with_tenant(ctx_, req.tenant_id);
        service::report_definition_service definitions(tenant_ctx);
        const auto composite = definitions.get_definition(sg(req.definition_id));
        if (!composite)
            throw std::runtime_error("The composite definition " + req.definition_id +
                                     " does not exist.");

        if (composite->report_type != workflow::group_type_diff)
            throw std::runtime_error(
                std::format("The group type '{}' has no combination yet.", composite->report_type));

        // A diff compares one baseline run with one candidate run, so each role is
        // filled exactly once and each run completed.
        service::report_instance_service instances(tenant_ctx);
        const auto completed = instance_states_.require("completed");
        std::map<std::string, std::string> run_of_role;
        std::map<std::string, std::string> id_of_role;
        for (const auto& member : req.members) {
            if (run_of_role.contains(member.member_role))
                throw std::runtime_error(std::format("A diff compares one run per role, and {} "
                                                     "fills role {} a second time.",
                                                     member.definition_name,
                                                     member.member_role));
            const auto run = instances.get_instance(sg(member.report_instance_id));
            if (!run || run->fsm_state_id != completed)
                throw std::runtime_error(std::format("The {} run of {} did not complete.",
                                                     member.member_role,
                                                     member.definition_name));
            run_of_role[member.member_role] = run->name;
            id_of_role[member.member_role] = member.report_instance_id;
        }
        for (const auto role : {workflow::role_baseline, workflow::role_candidate})
            if (!run_of_role.contains(std::string(role)))
                throw std::runtime_error(std::format(
                    "A diff needs a {} member, and {} names none.", role, composite->name));

        // Every difference a diff reports must be one of the engines, so two runs
        // that read different inputs are refused, naming each input.
        const auto differences =
            service::run_comparison_service(tenant_ctx)
                .differences(id_of_role[std::string(workflow::role_baseline)],
                             id_of_role[std::string(workflow::role_candidate)]);
        if (!differences.empty()) {
            std::string named;
            constexpr std::size_t named_at_most = 5;
            for (std::size_t i = 0; i < differences.size() && i < named_at_most; ++i) {
                const auto& d = differences[i];
                named += std::format("{}{} {} ({} against {})",
                                     i == 0 ? "" : "; ",
                                     d.input,
                                     d.subject,
                                     d.baseline.value_or("none"),
                                     d.candidate.value_or("none"));
            }
            if (differences.size() > named_at_most)
                named += std::format("; and {} more", differences.size() - named_at_most);
            throw std::runtime_error(
                std::format("The baseline and the candidate read different inputs, so the diff "
                            "cannot attribute a difference to the engines: {}.",
                            named));
        }

        composite_members_result result;
        result.success = true;
        result.message = std::format("Compares {} with {}.",
                                     run_of_role[std::string(workflow::role_candidate)],
                                     run_of_role[std::string(workflow::role_baseline)]);
        result.members = req.members;
        wf->complete(ores::utility::codec::json::write(result));
    } catch (const std::exception& e) {
        ORES_LOG_SEV(lg(), error) << "combine_members failed | instance=" << req.report_instance_id
                                  << ": " << e.what();
        wf->fail(e.what());
    }
    std::move(delivery).commit();
}

}
