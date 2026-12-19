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
#ifndef ORES_REPORTING_CORE_MESSAGING_REPORT_INSTANCE_TRIGGER_HANDLER_HPP
#define ORES_REPORTING_CORE_MESSAGING_REPORT_INSTANCE_TRIGGER_HANDLER_HPP

#include "ores.database/domain/context.hpp"
#include "ores.database/query_builder/execute.hpp"
#include "ores.database/service/tenant_context.hpp"
#include "ores.logging/logger.hpp"
#include "ores.nats/domain/headers.hpp"
#include "ores.nats/domain/message.hpp"
#include "ores.nats/domain/wire_codec.hpp"
#include "ores.nats/service/client.hpp"
#include "ores.nats/service/nats_client.hpp"
#include "ores.ore.core/results/output_catalogue.hpp"
#include "ores.platform/time/datetime.hpp"
#include "ores.reporting.api/messaging/report_operations_protocol.hpp"
#include "ores.reporting.api/workflow/composite_report_workflow.hpp"
#include "ores.reporting.api/workflow/report_execution_workflow.hpp"
#include "ores.reporting.core/repository/cut_kind_repository.hpp"
#include "ores.reporting.core/repository/cut_repository.hpp"
#include "ores.reporting.core/repository/engine_settings_repository.hpp"
#include "ores.reporting.core/repository/report_configuration_repository.hpp"
#include "ores.reporting.core/repository/report_type_configuration_type_repository.hpp"
#include "ores.reporting.core/service/composite_plan.hpp"
#include "ores.reporting.core/service/cut_assembly.hpp"
#include "ores.reporting.core/service/cut_resolution_service.hpp"
#include "ores.reporting.core/service/cut_state.hpp"
#include "ores.reporting.core/service/nats_cut_body_reader.hpp"
#include "ores.reporting.core/service/report_configuration_service.hpp"
#include "ores.reporting.core/service/report_definition_service.hpp"
#include "ores.reporting.core/service/report_instance_service.hpp"
#include "ores.reporting.core/service/report_run_admission_service.hpp"
#include "ores.reporting.core/service/report_run_grant_service.hpp"
#include "ores.reporting.core/service/report_type_service.hpp"
#include "ores.reporting.core/service/run_engine.hpp"
#include "ores.reporting.core/service/run_requirements.hpp"
#include "ores.reporting.core/service/tenant_service_session.hpp"
#include "ores.security/jwt/jwt_authenticator.hpp"
#include "ores.service/messaging/handler_helpers.hpp"
#include "ores.service/service/request_context.hpp"
#include "ores.utility/codec/json_codec.hpp"
#include "ores.utility/domain/protocol_codec.hpp"
#include "ores.workflow.api/messaging/workflow_protocol.hpp"
#include "ores.workflow.core/service/fsm_state_map.hpp"
#include <boost/uuid/random_generator.hpp>
#include <boost/uuid/uuid.hpp>
#include <boost/uuid/uuid_io.hpp>
#include <chrono>
#include <expected>
#include <format>
#include <limits>
#include <optional>
#include <string>
#include <string_view>
#include <utility>
#include <vector>

namespace ores::reporting::messaging {

namespace {

// The concurrency policy codes the change-reason-free seed defines. Stated once
// so a reader sees the exact set this handler depends on; a fourth policy in the
// seed would have to be added here too, and the unknown-policy branch is what
// catches it if it is not.
constexpr std::string_view policy_fail = "fail";
constexpr std::string_view policy_queue = "queue";
constexpr std::string_view policy_skip = "skip";

inline auto& report_instance_trigger_handler_lg() {
    static auto instance =
        ores::logging::make_logger("ores.reporting.messaging.report_instance_trigger_handler");
    return instance;
}
} // namespace

using ores::service::messaging::decode;
using ores::service::messaging::error_reply;
using ores::service::messaging::reply;
using namespace ores::logging;

/**
 * @brief Hand-crafted NATS handler for the report instance trigger operation.
 *
 * Lives outside the codegen-generated handlers because it is not entity CRUD:
 * it creates a report instance, applies the definition's concurrency policy,
 * and dispatches a workflow. It serves the operation subject
 * reporting.v1.ops.trigger_report_instance, which the scheduler publishes and
 * the shell can call by hand.
 *
 * The tenant comes from the request rather than from the caller's token,
 * because the scheduler runs as one service account in one tenant while
 * definitions belong to the tenants that scheduled them. The caller's
 * permission check is what decides whether it may act in that tenant.
 *
 * Every path answers. A trigger that cannot be honoured returns a failed
 * result naming why, so a scheduled run is never recorded as a success while
 * producing nothing.
 */
class report_instance_trigger_handler {
public:
    report_instance_trigger_handler(ores::nats::service::client& nats,
                                    const ores::database::context& ctx,
                                    std::optional<ores::security::jwt::jwt_authenticator> verifier,
                                    ores::workflow::service::fsm_state_map instance_states,
                                    ores::nats::service::nats_client& svc_nats)
        : nats_(nats)
        , ctx_(ctx)
        , verifier_(verifier)
        , instance_states_(instance_states)
        , svc_nats_(svc_nats) {}

    void trigger(ores::nats::message msg) {
        ORES_LOG_SEV(report_instance_trigger_handler_lg(), debug) << "Handling " << msg.subject;
        auto req_ctx_expected = ores::service::service::make_request_context(ctx_, msg, verifier_);
        if (!req_ctx_expected) {
            error_reply(nats_, msg, req_ctx_expected.error());
            return;
        }
        const auto& req_ctx = *req_ctx_expected;

        auto req = decode<trigger_report_instance_request>(msg);
        if (!req) {
            error_reply(nats_, msg, ores::service::error_code::bad_request);
            return;
        }

        trigger_report_instance_response response;
        try {
            trigger_one(req_ctx, *req, response, msg);
        } catch (const std::exception& e) {
            ORES_LOG_SEV(report_instance_trigger_handler_lg(), error)
                << "Trigger failed: " << e.what();
            response.result.outcome = ores::utility::domain::outcome::failed;
            response.result.code = "trigger_failed";
            response.result.message = e.what();
        }
        reply(nats_, msg, response);
    }

private:
    /**
     * @brief Runs one trigger, writing its outcome into @p response.
     *
     * The response's result starts as ok and is set to failed, with the reason,
     * wherever the trigger cannot proceed.
     */
    void trigger_one(const ores::database::context& req_ctx,
                     const trigger_report_instance_request& req,
                     trigger_report_instance_response& response,
                     const ores::nats::message& msg) {
        const auto tenant = boost::uuids::to_string(req.tenant_id);
        const auto definition_id = boost::uuids::to_string(req.report_definition_id);

        // A trigger that names no kind is the scheduler's, and creates a production
        // instance.
        const auto kind =
            req.kind.empty() ? std::string(workflow::instance_kind_production) : req.kind;
        if (!workflow::is_known_instance_kind(kind)) {
            response.result.outcome = ores::utility::domain::outcome::invalid;
            response.result.code = "unknown_instance_kind";
            response.result.message =
                std::format("Report instance kind '{}' is not one of production or package.", kind);
            ORES_LOG_SEV(report_instance_trigger_handler_lg(), warn) << response.result.message;
            return;
        }
        // Scoped from the authenticated context, not the base one: the
        // authenticated context carries the actor, roles and visible parties
        // the request resolved to.
        const auto tenant_ctx =
            ores::database::service::tenant_context::with_tenant(req_ctx, tenant);

        service::report_definition_service def_svc(tenant_ctx);
        const auto def = def_svc.get_definition(req.report_definition_id);
        if (!def) {
            response.result.outcome = ores::utility::domain::outcome::missing;
            response.result.code = "definition_not_found";
            response.result.message =
                std::format("No report definition {} in tenant {}.", definition_id, tenant);
            ORES_LOG_SEV(report_instance_trigger_handler_lg(), warn) << response.result.message;
            return;
        }

        const auto policy = def->concurrency_policy;
        if (policy != policy_fail && policy != policy_queue && policy != policy_skip) {
            response.result.outcome = ores::utility::domain::outcome::invalid;
            response.result.code = "unknown_concurrency_policy";
            response.result.message = std::format(
                "Report definition {} states concurrency policy '{}', which is not one of "
                "fail, queue or skip.",
                definition_id,
                policy);
            ORES_LOG_SEV(report_instance_trigger_handler_lg(), warn) << response.result.message;
            return;
        }

        // The run's configuration decides which phases the workflow builds, so a
        // definition that states a code nobody implements is refused before an
        // instance exists to be stuck in.
        if (!workflow::is_known_pre_processing(def->pre_processing)) {
            response.result.outcome = ores::utility::domain::outcome::invalid;
            response.result.code = "unknown_pre_processing";
            response.result.message =
                std::format("Report definition {} states pre-processing '{}', which is not one of "
                            "execute or substitute.",
                            definition_id,
                            def->pre_processing);
            ORES_LOG_SEV(report_instance_trigger_handler_lg(), warn) << response.result.message;
            return;
        }
        if (def->pre_processing == workflow::pre_processing_substitute &&
            def->prepared_input_key.empty()) {
            response.result.outcome = ores::utility::domain::outcome::invalid;
            response.result.code = "missing_prepared_input";
            response.result.message =
                std::format("Report definition {} substitutes pre-processing but names no "
                            "prepared input archive.",
                            definition_id);
            ORES_LOG_SEV(report_instance_trigger_handler_lg(), warn) << response.result.message;
            return;
        }
        if (!workflow::is_known_post_processing(def->post_processing)) {
            response.result.outcome = ores::utility::domain::outcome::invalid;
            response.result.code = "unknown_post_processing";
            response.result.message =
                std::format("Report definition {} states post-processing '{}', which is not one of "
                            "execute or ignore.",
                            definition_id,
                            def->post_processing);
            ORES_LOG_SEV(report_instance_trigger_handler_lg(), warn) << response.result.message;
            return;
        }
        try {
            (void)ores::ore::results::family_selection_of(def->skipped_families);
        } catch (const std::invalid_argument& e) {
            response.result.outcome = ores::utility::domain::outcome::invalid;
            response.result.code = "unknown_skipped_family";
            response.result.message =
                std::format("Report definition {} skips a family that does not exist: {}",
                            definition_id,
                            e.what());
            ORES_LOG_SEV(report_instance_trigger_handler_lg(), warn) << response.result.message;
            return;
        }

        // Report types and their requirements are system-wide lookups seeded
        // for the system tenant only, so they are read there whatever tenant
        // owns the definition.
        const auto system_ctx =
            ores::database::service::tenant_context::with_system_tenant(req_ctx);
        service::report_type_service type_svc(system_ctx);
        const auto type = type_svc.get_type(def->report_type);
        if (!type) {
            response.result.outcome = ores::utility::domain::outcome::invalid;
            response.result.code = "unknown_report_type";
            response.result.message =
                std::format("Report definition {} states report type '{}', which is not seeded.",
                            definition_id,
                            def->report_type);
            ORES_LOG_SEV(report_instance_trigger_handler_lg(), warn) << response.result.message;
            return;
        }

        // The report execution workflow knows the kinds, and a composite passes its kind to
        // each child. Any other would run a package request as a production run, so it is
        // refused.
        const bool composite = type->workflow_type == workflow::composite_report_workflow_type;
        if (kind == workflow::instance_kind_package && !composite &&
            type->workflow_type != workflow::report_execution_workflow_type) {
            response.result.outcome = ores::utility::domain::outcome::invalid;
            response.result.code = "no_packages_to_build";
            response.result.message =
                std::format("Report type '{}' runs the {} workflow, which does not build ORE "
                            "packages.",
                            def->report_type,
                            type->workflow_type);
            ORES_LOG_SEV(report_instance_trigger_handler_lg(), warn) << response.result.message;
            return;
        }

        const auto missing = find_missing_configuration_types(system_ctx, tenant_ctx, *def);
        if (!missing.empty()) {
            std::string names;
            for (const auto& code : missing) {
                if (!names.empty())
                    names += ", ";
                names += code;
            }
            response.result.outcome = ores::utility::domain::outcome::invalid;
            response.result.code = "missing_configuration";
            response.result.message =
                std::format("Report definition {} does not bind these configuration types, "
                            "which report type '{}' requires: {}.",
                            definition_id,
                            def->report_type,
                            names);
            ORES_LOG_SEV(report_instance_trigger_handler_lg(), warn) << response.result.message;
            return;
        }

        // A package that substitutes its input has nothing to build: the archive the
        // definition names is its package.
        if (kind == workflow::instance_kind_package &&
            def->pre_processing != workflow::pre_processing_execute) {
            response.result.outcome = ores::utility::domain::outcome::invalid;
            response.result.code = "no_packages_to_build";
            response.result.message =
                std::format("Report definition {} substitutes its input, so it has no packages "
                            "to build: the archive it names is its package.",
                            definition_id);
            ORES_LOG_SEV(report_instance_trigger_handler_lg(), warn) << response.result.message;
            return;
        }

        // A composite reads its members before it is admitted: the wait on them is
        // budgeted from their chains, and each one it launches must hold a consent to run,
        // which only this trigger can secure while a person is asking.
        std::optional<service::composite_plan> members_plan;
        if (composite) {
            auto planned = service::plan_composite(tenant_ctx, system_ctx, *def, kind);
            if (!planned) {
                response.result.outcome = ores::utility::domain::outcome::invalid;
                response.result.code = "composite_not_planned";
                response.result.message = planned.error();
                ORES_LOG_SEV(report_instance_trigger_handler_lg(), warn) << response.result.message;
                return;
            }
            members_plan = std::move(*planned);
        }

        // The concurrency policy governs production runs. A package instance neither
        // waits for one nor holds one up.
        const auto in_flight = kind == workflow::instance_kind_production ?
                                   find_in_flight(tenant, definition_id) :
                                   std::optional<std::string>{};

        boost::uuids::uuid initial_state = instance_states_.require("pending");
        bool dispatch = true;
        std::string note;
        if (in_flight) {
            note = std::format("An instance of this definition is already in flight ({}).",
                               *in_flight);
            if (policy == policy_queue) {
                initial_state = instance_states_.require("queued");
            } else if (policy == policy_skip) {
                initial_state = instance_states_.require("skipped");
            } else {
                initial_state = instance_states_.require("failed");
            }
            dispatch = false;
        }

        boost::uuids::random_generator rg;

        // The scheduler's firing is what makes this a scheduled trigger: a
        // request that names a job instance was published by the scheduler, and
        // one that names none was sent by hand. The job itself comes from the
        // definition, which is where the scheduler set it when it activated the
        // definition.
        const auto scheduled = req.job_instance_id != 0;
        if (scheduled && !def->scheduler_job_id) {
            response.result.outcome = ores::utility::domain::outcome::invalid;
            response.result.code = "unscheduled_definition";
            response.result.message =
                std::format("Report definition {} was fired by scheduler job instance {}, but the "
                            "definition names no scheduler job.",
                            definition_id,
                            req.job_instance_id);
            ORES_LOG_SEV(report_instance_trigger_handler_lg(), warn) << response.result.message;
            return;
        }

        // The run resolves the app version it executes once, here: the trigger's
        // pin, else the report's, else the tenant's default, else the platform's.
        // The cut states it and the compute step submits it, so neither chooses
        // an engine of its own. A run with no version to execute is refused
        // before an instance exists.
        const auto engine = resolve_engine_of(*def, req);
        if (!engine) {
            response.result.outcome = ores::utility::domain::outcome::invalid;
            response.result.code = "engine_not_resolved";
            response.result.message = engine.error();
            ORES_LOG_SEV(report_instance_trigger_handler_lg(), warn) << response.result.message;
            // A person reads the answer. Nobody reads the answer to the scheduler, so its run is
            // recorded as failed with the reason.
            if (scheduled)
                response.report_instance_id =
                    record_refused_run(tenant_ctx, *def, req, kind, engine.error());
            return;
        }

        // The run resolves its definition's cut selection before it admits
        // anything, and records the body it resolved: the selection may have
        // moved since the last run, so the two are different facts. A selection
        // that resolves to nothing refuses the run here, before an instance
        // exists to be looked at.
        std::optional<service::cut_resolution> resolved_cut;
        if (!req.cut_id.empty()) {
            // A composite states the cut its member prices from, so every member reads
            // one body. The selection is not read: the composite already resolved it.
            const auto pinned = pinned_cut(tenant_ctx, req.cut_id);
            if (!pinned.ok()) {
                response.result.outcome = ores::utility::domain::outcome::invalid;
                response.result.code = "cut_not_resolved";
                response.result.message = pinned.refusal;
                ORES_LOG_SEV(report_instance_trigger_handler_lg(), warn) << response.result.message;
                return;
            }
            const auto fixed = pinned.cut->engine_version;
            if (fixed && *fixed != engine->engine_version) {
                response.result.outcome = ores::utility::domain::outcome::invalid;
                response.result.code = "cut_engine_mismatch";
                response.result.message = std::format(
                    "The cut {} states engine {}, and this run resolved engine {} from its "
                    "{}. Pin the run to the cut's engine, or take a new cut.",
                    pinned.label.value_or(boost::uuids::to_string(pinned.cut->id)),
                    *fixed,
                    engine->engine_version,
                    engine->source);
                ORES_LOG_SEV(report_instance_trigger_handler_lg(), warn) << response.result.message;
                return;
            }
            resolved_cut = pinned;
        } else if (def->cut_kind_code && !def->cut_kind_code->empty()) {
            if (!states_cut_inputs(req)) {
                ORES_LOG_SEV(report_instance_trigger_handler_lg(), info)
                    << "Report definition " << definition_id << " selects the cut kind "
                    << *def->cut_kind_code << ", and this trigger states no covered date, "
                    << "scope or rates centre, so the run records no resolved cut.";
            } else {
                const auto resolution = resolve_cut(tenant_ctx, *def, req, req_ctx, msg, *engine);
                if (!resolution.ok()) {
                    response.result.outcome = ores::utility::domain::outcome::invalid;
                    response.result.code = "cut_not_resolved";
                    response.result.message = resolution.refusal;
                    ORES_LOG_SEV(report_instance_trigger_handler_lg(), warn)
                        << response.result.message;
                    return;
                }
                // A cut taken before the run fixed the engine it states. A run
                // that would execute another would price that body with an
                // engine the body does not name, so it is refused and the
                // sentence names both.
                const auto fixed = resolution.cut ? resolution.cut->engine_version : std::nullopt;
                if (fixed && *fixed != engine->engine_version) {
                    response.result.outcome = ores::utility::domain::outcome::invalid;
                    response.result.code = "cut_engine_mismatch";
                    response.result.message = std::format(
                        "The cut {} states engine {}, and this run resolved engine {} from its "
                        "{}. Pin the run to the cut's engine, or take a new cut.",
                        resolution.label.value_or(boost::uuids::to_string(resolution.cut->id)),
                        *fixed,
                        engine->engine_version,
                        engine->source);
                    ORES_LOG_SEV(report_instance_trigger_handler_lg(), warn)
                        << response.result.message;
                    return;
                }
                resolved_cut = resolution;
            }
        }

        // The run's authority is the report's consent to run, and a definition
        // that no schedule ever ran holds none. A person asking for a run
        // consents here, on their own token; a definition that already holds a
        // consent returns it unchanged, so a schedule and a person share one.
        // The scheduler's own firing relays no person, and by then the
        // definition already holds the consent its schedule created.
        const auto grant = ensure_run_grant(req_ctx, *def, msg);
        if (!grant) {
            response.result.outcome = ores::utility::domain::outcome::failed;
            response.result.code = "no_run_grant";
            response.result.message = grant.error();
            ORES_LOG_SEV(report_instance_trigger_handler_lg(), warn) << response.result.message;
            return;
        }
        // A composite's children are started by the service, which relays no person, so
        // each launched member holds its consent before the composite runs.
        if (members_plan) {
            for (const auto& member : members_plan->launched) {
                const auto member_grant = ensure_run_grant(req_ctx, member, msg);
                if (!member_grant) {
                    response.result.outcome = ores::utility::domain::outcome::failed;
                    response.result.code = "no_run_grant";
                    response.result.message =
                        std::format("The member {} holds no consent to run: {}",
                                    member.name,
                                    member_grant.error());
                    ORES_LOG_SEV(report_instance_trigger_handler_lg(), warn)
                        << response.result.message;
                    return;
                }
            }
        }

        // An instance is one occurrence of the definition, and the natural key
        // is unique per tenant, so two runs of one definition cannot share a
        // name. The run's start is what distinguishes them.
        const auto now = std::chrono::system_clock::now();
        service::report_run_admission_service::plan plan;
        plan.definition_id = def->id;
        plan.tenant_id = def->tenant_id;
        plan.party_id = def->party_id;
        plan.name = std::format("{}{} {}",
                                def->name,
                                kind == workflow::instance_kind_package ? " (package)" : "",
                                ores::platform::time::datetime::to_db_string(now));
        plan.description = def->description;
        plan.trigger_type = scheduled ? std::string("scheduled") : std::string("on_demand");
        plan.scheduler_job_id = scheduled ? def->scheduler_job_id : std::nullopt;
        plan.schedule_job_run_id =
            scheduled ? std::optional<std::int64_t>(req.job_instance_id) : std::nullopt;
        plan.kind = kind;
        plan.output_message = note;
        // The run's authority is fixed at admission: the instance records the
        // grant the definition held now, so a later schedule or unschedule
        // cannot change the authority of this run.
        plan.run_grant_id = *grant;
        plan.fsm_state_id = initial_state;
        // The run reads the engine run settings its definition binds, so it
        // records which ones and at which version. A run already produced keeps
        // what it ran with, whatever a later change makes official.
        const auto engine_settings = engine_settings_of(tenant_ctx, *def);
        plan.engine_settings_id = engine_settings.first;
        plan.engine_settings_version = engine_settings.second;
        // The run records the cut it resolved, with the label, kind and instant
        // the resolution answered, so the run's own card names the body it
        // priced from without a second read.
        if (resolved_cut && resolved_cut->cut)
            plan.cut = service::report_run_admission_service::resolved_cut{
                .id = resolved_cut->cut->id,
                .label = resolved_cut->label,
                .kind_code = resolved_cut->cut->kind_code,
                .timepoint = resolved_cut->cut->timepoint};
        plan.app_version_id = engine->app_version_id;
        plan.device = engine->device;
        if (!req.parent_instance_id.empty()) {
            boost::uuids::string_generator sg;
            plan.parent_instance_id = sg(req.parent_instance_id);
            plan.member_role = req.member_role;
        }
        // Only an instance that will run states when it started. One that is
        // queued, skipped or failed never began.
        if (dispatch) {
            plan.started_at = now;
        }

        service::report_run_admission_service admission(tenant_ctx);
        const auto receipt = admission.admit(plan);

        const auto inst_id_str = boost::uuids::to_string(receipt.instance_id);
        // The run is recorded before its workflow is asked for, and the answer
        // names it, so a caller is told which run it asked for even when
        // starting that run fails afterwards.
        response.report_instance_id = inst_id_str;

        if (dispatch) {
            try {
                dispatch_workflow(req,
                                  *def,
                                  kind,
                                  type->workflow_type,
                                  inst_id_str,
                                  *grant,
                                  *engine,
                                  members_plan ? members_plan->await_budget :
                                                 std::chrono::seconds{0},
                                  rg,
                                  msg);
            } catch (const std::exception& e) {
                // A run that was recorded but never asked for is failed here.
                // Nothing retries it, and the in-flight check counts any
                // non-terminal instance, so leaving it pending would hold every
                // later run of this definition behind work that will never
                // happen.
                const auto marked = mark_dispatch_failed(tenant_ctx, receipt.instance_id, e.what());
                response.result.outcome = ores::utility::domain::outcome::failed;
                response.result.code = "dispatch_failed";
                response.result.message =
                    std::format("Report instance {} was created but its workflow could not be "
                                "started: {}{}",
                                inst_id_str,
                                e.what(),
                                marked ? "" :
                                         ", and it could not be marked failed, so it still "
                                         "holds this definition");
                ORES_LOG_SEV(report_instance_trigger_handler_lg(), error)
                    << response.result.message;
                return;
            }
        }

        ORES_LOG_SEV(report_instance_trigger_handler_lg(), info)
            << "Created report instance " << inst_id_str << " for definition " << definition_id
            << (dispatch ? " and dispatched its workflow" : " without dispatching a workflow");

        response.result.code = dispatch ? "triggered" : "not_dispatched";
        response.result.message = std::format("Report instance {} created.", inst_id_str);
    }

    /**
     * @brief Records a scheduled run that was refused, as failed and with the reason.
     *
     * A failure to record is logged and not thrown, so the caller still answers with the
     * reason of the refusal.
     *
     * @return the id of the run, empty when it could not be recorded.
     */
    std::string record_refused_run(const ores::database::context& tenant_ctx,
                                   const ores::reporting::domain::report_definition& def,
                                   const trigger_report_instance_request& req,
                                   const std::string& kind,
                                   const std::string& reason) {
        try {
            service::report_run_admission_service::plan plan;
            plan.definition_id = def.id;
            plan.tenant_id = def.tenant_id;
            plan.party_id = def.party_id;
            plan.name = std::format(
                "{} {}",
                def.name,
                ores::platform::time::datetime::to_db_string(std::chrono::system_clock::now()));
            plan.description = def.description;
            plan.trigger_type = "scheduled";
            plan.scheduler_job_id = def.scheduler_job_id;
            plan.schedule_job_run_id = req.job_instance_id;
            plan.kind = kind;
            plan.output_message = reason;
            plan.fsm_state_id = instance_states_.require("failed");
            return boost::uuids::to_string(
                service::report_run_admission_service(tenant_ctx).admit(plan).instance_id);
        } catch (const std::exception& e) {
            ORES_LOG_SEV(report_instance_trigger_handler_lg(), error)
                << "Could not record the refused run of " << def.name << ": " << e.what();
            return {};
        }
    }

    /**
     * @brief Marks a run failed whose workflow could not be started.
     *
     * The run never began, so nothing else will move it, and a failure to
     * record that is logged rather than thrown: the caller is already being
     * told why its run did not start.
     */
    bool mark_dispatch_failed(const ores::database::context& tenant_ctx,
                              const boost::uuids::uuid& instance_id,
                              std::string_view reason) {
        try {
            service::report_instance_service inst_svc(tenant_ctx);
            auto inst = inst_svc.get_instance(instance_id);
            if (!inst) {
                ORES_LOG_SEV(report_instance_trigger_handler_lg(), warn)
                    << "Could not find report instance " << boost::uuids::to_string(instance_id)
                    << " to mark it failed";
                return false;
            }
            inst->fsm_state_id = instance_states_.require("failed");
            inst->change_reason_code = "system.dispatch_failed";
            inst->change_commentary = std::string(reason);
            inst_svc.save_instance(*inst);
            return true;
        } catch (const std::exception& e) {
            ORES_LOG_SEV(report_instance_trigger_handler_lg(), error)
                << "Could not mark report instance " << boost::uuids::to_string(instance_id)
                << " failed: " << e.what();
            return false;
        }
    }

    /**
     * @brief The cut a composite stated for this run, or the sentence that refuses it.
     */
    service::cut_resolution pinned_cut(const ores::database::context& tenant_ctx,
                                       const std::string& cut_id) {
        service::cut_resolution out;
        repository::cut_repository cuts;
        const auto found = cuts.read_latest(tenant_ctx, cut_id);
        if (found.empty()) {
            out.refusal = std::format("The cut {} this run was given does not exist.", cut_id);
            return out;
        }
        out.cut = found.front();
        repository::cut_kind_repository kinds;
        for (const auto& kind : kinds.read_latest(tenant_ctx))
            if (kind.code == out.cut->kind_code)
                out.label = service::cut_label_of(*out.cut, kind);
        return out;
    }

    /**
     * @brief Whether the trigger states the three facts a resolution reads.
     *
     * A resolution needs the covered date, the scope and the rates centre, and
     * none of them is the definition's: they belong to the run. A trigger that
     * states none of them records no cut, and the run's own resolution records
     * it when the run settings state them.
     */
    static bool states_cut_inputs(const trigger_report_instance_request& req) {
        return !req.covered_date.empty() && !req.scope_code.empty() &&
               !req.business_centre_code.empty();
    }

    /**
     * @brief The cut the definition's selection resolves to, or the sentence
     * that refuses the run.
     *
     * The selection is read from the definition and never from the caller, and a
     * selection that resolves to nothing refuses the run before anything is
     * admitted.
     */
    service::cut_resolution resolve_cut(const ores::database::context& tenant_ctx,
                                        const ores::reporting::domain::report_definition& def,
                                        const trigger_report_instance_request& req,
                                        const ores::database::context& req_ctx,
                                        const ores::nats::message& msg,
                                        const service::run_engine& engine) {
        service::cut_selection selection;
        selection.kind_code = *def.cut_kind_code;
        selection.cut_id = def.cut_id;

        service::cut_resolution_context cut_ctx;
        cut_ctx.covered_date =
            ores::platform::time::datetime::from_iso8601_utc(req.covered_date + "T00:00:00Z");
        cut_ctx.scope_code = req.scope_code;
        cut_ctx.business_centre_code = req.business_centre_code;
        cut_ctx.party_id = def.party_id;
        cut_ctx.run_instant = std::chrono::system_clock::now();
        cut_ctx.taken_by = req_ctx.service_account();
        // A kind whose rule fixes the body at the instant the run starts has no
        // candidate cut to read: the run states the body, so the run assembles
        // it. The reads are the components' own, made as the person who asked
        // for the run, and a part they cannot answer is stated in the body's
        // note rather than invented.
        if (mints_at_the_run_instant(tenant_ctx, selection.kind_code)) {
            service::nats_cut_body_reader reader(tenant_ctx, nats_, bearer_of(msg));
            service::cut_body_query query;
            query.party_id = def.party_id;
            query.business_centre_code = req.business_centre_code;
            query.timepoint = cut_ctx.run_instant;
            query.engine = engine;
            cut_ctx.body = service::body_of_facts(reader.read(query));
        }

        service::cut_resolution_service cuts(tenant_ctx);
        return cuts.resolve(selection, cut_ctx);
    }

    /**
     * @brief The app version the run executes, resolved by the compute service.
     *
     * The call is the reporting service's own, entered into the report's tenant,
     * so the tenant's defaults answer whether a person or the scheduler asked
     * for the run.
     */
    std::expected<service::run_engine, std::string>
    resolve_engine_of(const ores::reporting::domain::report_definition& def,
                      const trigger_report_instance_request& req) {
        const auto session = service::enter_tenant_as_service(svc_nats_, def.tenant_id);
        if (!session)
            return std::unexpected(session.error());
        return service::resolve_run_engine(*session, req.app_version_id, req.device, def);
    }

    /**
     * @brief Whether the kind fixes its body at the instant the run starts.
     *
     * The rule is the kind's and is read from the store, so a firm that seeds its
     * own live kind is answered without a change here. A kind the store does not
     * hold answers no, and the resolution refuses it by name.
     */
    bool mints_at_the_run_instant(const ores::database::context& tenant_ctx,
                                  const std::string& kind_code) {
        repository::cut_kind_repository kinds;
        for (const auto& kind : kinds.read_latest(tenant_ctx)) {
            if (kind.code != kind_code)
                continue;
            return kind.resolution_rule_code == service::resolution_rules::run_instant;
        }
        return false;
    }

    /**
     * @brief The caller's Authorization header, as the message carries it.
     *
     * The body's parts belong to other components, and their reads answer as the
     * person the run acts for rather than as this service's own grant.
     */
    static std::string bearer_of(const ores::nats::message& msg) {
        const auto it = msg.headers.find(std::string(ores::nats::headers::authorization));
        return it == msg.headers.end() ? std::string{} : it->second;
    }

    /**
     * @brief The engine run settings the definition binds, and the version in
     * force.
     *
     * A definition that binds none, or whose binding names a configuration with
     * no settings row, answers nothing: a run records what it reads and invents
     * nothing.
     */
    std::pair<std::optional<boost::uuids::uuid>, std::optional<int>>
    engine_settings_of(const ores::database::context& tenant_ctx,
                       const ores::reporting::domain::report_definition& def) {
        const auto bindings =
            repository::report_configuration_repository{}.read_latest_by_report_definition_id(
                tenant_ctx, boost::uuids::to_string(def.id), 0, 1000);
        for (const auto& binding : bindings) {
            if (binding.configuration_type_code != "engine_settings")
                continue;
            const auto settings =
                repository::engine_settings_repository{}.read_latest_by_configuration_id(
                    tenant_ctx, boost::uuids::to_string(binding.configuration_id), 0, 1);
            if (settings.empty())
                return {std::nullopt, std::nullopt};
            return {settings.front().id, settings.front().version};
        }
        return {std::nullopt, std::nullopt};
    }

    /**
     * @brief The configuration types the definition's report type requires
     * and the definition does not bind.
     *
     * The requirements are read under the system tenant, where they are
     * seeded; the bindings under the definition's own tenant.
     */
    std::vector<std::string>
    find_missing_configuration_types(const ores::database::context& system_ctx,
                                     const ores::database::context& tenant_ctx,
                                     const ores::reporting::domain::report_definition& def) {
        repository::report_type_configuration_type_repository requirement_repo(system_ctx);
        std::vector<std::string> required;
        for (const auto& r : requirement_repo.read_latest_by_report_type(def.report_type))
            required.push_back(r.configuration_type_code);

        service::report_configuration_service binding_svc(tenant_ctx);
        const auto definition_id = boost::uuids::to_string(def.id);
        std::vector<std::string> bound;
        for (const auto& b : binding_svc.list_report_configurations_by_report_definition_id(
                 definition_id, 0, std::numeric_limits<std::uint32_t>::max()))
            bound.push_back(b.configuration_type_code);

        return service::missing_configuration_types(required, bound);
    }

    /**
     * @brief The id of an instance of this definition that has not finished.
     *
     * Read through the database rather than the generated repository, which
     * offers no filter by definition or by state.
     */
    std::optional<std::string> find_in_flight(const std::string& tenant,
                                              const std::string& definition_id) {
        const auto rows = ores::database::query_builder::execute_parameterized_string_query(
            ctx_,
            "SELECT coalesce(ores_reporting_in_flight_instance_fn($1::uuid, $2::uuid)::text, '')",
            {tenant, definition_id},
            report_instance_trigger_handler_lg(),
            "Reading the in-flight report instance");
        if (rows.empty() || rows.front().empty()) {
            return std::nullopt;
        }
        return rows.front();
    }

    /**
     * @brief The consent this run acts under, created from the person asking
     * when the definition holds none.
     *
     * The person's own token is what carries their authority: IAM issues a run
     * grant to the account the token names, and only that account's token can
     * ask for it. The scheduled firing carries a service token and no
     * delegated person, which is why its definition must already hold the
     * consent its schedule created.
     */
    std::expected<boost::uuids::uuid, std::string>
    ensure_run_grant(const ores::database::context& request_ctx,
                     const ores::reporting::domain::report_definition& def,
                     const ores::nats::message& msg) {
        const auto token = ores::nats::service::extract_actor_bearer(msg);
        if (token.empty())
            return std::unexpected(
                std::format("Report definition {} holds no consent to run, and this trigger "
                            "carries no person to give one. Schedule it, or trigger it from a "
                            "person's session.",
                            boost::uuids::to_string(def.id)));
        service::report_run_grant_service grants(request_ctx, svc_nats_.with_delegation(token));
        return grants.ensure(def);
    }

    void dispatch_workflow(const trigger_report_instance_request& req,
                           const ores::reporting::domain::report_definition& def,
                           const std::string& kind,
                           const std::string& workflow_type,
                           const std::string& instance_id,
                           const boost::uuids::uuid& run_grant_id,
                           const service::run_engine& engine,
                           std::chrono::seconds await_budget,
                           boost::uuids::random_generator& rg,
                           const ores::nats::message& msg) {
        // The run's configuration travels into the start message so the chain
        // the workflow builds is reproducible from the definition row alone.
        // The workflow is the one the report type names, so a new kind of
        // report is a seeded type and a registered workflow, not a code change
        // here.
        report_execution_request exec_req{
            .report_instance_id = instance_id,
            .definition_id = boost::uuids::to_string(def.id),
            .tenant_id = boost::uuids::to_string(req.tenant_id),
            .party_id = boost::uuids::to_string(def.party_id),
            .run_grant_id = boost::uuids::to_string(run_grant_id),
            .correlation_id = instance_id,
            .pre_processing = def.pre_processing,
            .prepared_input_key = def.prepared_input_key,
            .post_processing = def.post_processing,
            .skipped_families = def.skipped_families,
            .kind = kind,
            .app_version_id = boost::uuids::to_string(engine.app_version_id),
            .device = engine.device,
            .await_budget_seconds = static_cast<int>(await_budget.count())};
        ores::workflow::messaging::start_workflow_message swm{
            .type = workflow_type,
            .tenant_id = boost::uuids::to_string(req.tenant_id),
            .request_json = ores::utility::codec::json::write(exec_req),
            .correlation_id = instance_id,
            .instance_id = boost::uuids::to_string(rg())};
        nats_.js_publish(ores::workflow::messaging::start_workflow_message::nats_subject,
                         ores::nats::default_wire_codec().encode(swm),
                         ores::nats::headers::with_publish_identity(
                             ores::nats::service::forwarded_caller_headers(msg), swm.instance_id));
    }

    ores::nats::service::client& nats_;
    ores::database::context ctx_;
    std::optional<ores::security::jwt::jwt_authenticator> verifier_;
    ores::workflow::service::fsm_state_map instance_states_;
    ores::nats::service::nats_client& svc_nats_;
};

} // namespace ores::reporting::messaging

#endif
