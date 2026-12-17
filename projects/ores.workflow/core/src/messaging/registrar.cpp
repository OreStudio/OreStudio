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
#include "ores.workflow.core/messaging/registrar.hpp"
#include "ores.dq.api/workflow/bundle_publish_workflow.hpp"
#include "ores.history.core/messaging/registrar.hpp"
#include "ores.history.core/service/dispatch_registry.hpp"
#include "ores.iam.api/workflow/provision_tenant_workflow.hpp"
#include "ores.logging/logger.hpp"
#include "ores.ore.api/workflow/ore_import_workflow.hpp"
#include "ores.ore.api/workflow/run_configuration_import_workflow.hpp"
#include "ores.refdata.api/workflow/book_apply_workflow.hpp"
#include "ores.refdata.api/workflow/counterparty_apply_workflow.hpp"
#include "ores.refdata.api/workflow/curve_family_member_add_workflow.hpp"
#include "ores.refdata.api/workflow/portfolio_apply_workflow.hpp"
#include "ores.reporting.api/workflow/composite_report_workflow.hpp"
#include "ores.reporting.api/workflow/engine_settings_apply_workflow.hpp"
#include "ores.reporting.api/workflow/report_execution_workflow.hpp"
#include "ores.service/messaging/step_command_stream.hpp"
#include "ores.telemetry.core/messaging/service_samples_protocol.hpp"
#include "ores.workflow.api/messaging/workflow_claim_messages.hpp"
#include "ores.workflow.api/messaging/workflow_protocol.hpp"
#include "ores.workflow.api/service/workflow_registry.hpp"
#include "ores.workflow.api/workflow/identity_workflow.hpp"
#include "ores.workflow.core/messaging/identity_step_handler.hpp"
#include "ores.workflow.core/messaging/workflow_claim_handler.hpp"
#include "ores.workflow.core/messaging/workflow_handler.hpp"
#include "ores.workflow.core/messaging/workflow_instance_history_provider_registrar.hpp"
#include "ores.workflow.core/messaging/workflow_instance_registrar.hpp"
#include "ores.workflow.core/messaging/workflow_query_handler.hpp"
#include "ores.workflow.core/messaging/workflow_step_history_provider_registrar.hpp"
#include "ores.workflow.core/messaging/workflow_step_registrar.hpp"
#include "ores.workflow.core/service/fsm_state_map.hpp"
#include "ores.workflow.core/service/workflow_engine.hpp"
#include <iterator>
#include <memory>
#include <optional>

namespace ores::workflow::messaging {

namespace {

using namespace ores::logging;
inline static std::string_view registrar_logger_name = "ores.workflow.messaging.registrar";
static auto& registrar_lg() {
    static auto instance = make_logger(registrar_logger_name);
    return instance;
}

// Function-local static: the returned subscription borrows the registry, so it
// has to outlive register_handlers, which runs once per service process.
ores::history::service::dispatch_registry& history_registry() {
    static ores::history::service::dispatch_registry instance;
    return instance;
}

} // namespace

std::vector<ores::nats::service::subscription>
registrar::register_handlers(ores::nats::service::client& nats,
                             const ores::database::context& ctx,
                             ores::security::jwt::jwt_authenticator signer) {

    std::vector<ores::nats::service::subscription> subs;
    constexpr auto qg = "ores.workflow.service";

    // Generated per-entity registrars (workflow instances and steps). Each wires
    // the standard CRUD surface -- list/save/delete/history -- to the generated
    // handler. subscription is move-only, so fold each returned vector in with
    // move iterators.
    const auto fold = [&subs](std::vector<ores::nats::service::subscription> s) {
        subs.insert(
            subs.end(), std::make_move_iterator(s.begin()), std::make_move_iterator(s.end()));
    };
    fold(register_workflow_instance_handlers(nats, ctx, signer));
    fold(register_workflow_step_handlers(nats, ctx, signer));
    fold(register_identity_step_handlers(nats, qg));

    // The history family is the same shape as the messaging one: a generated
    // provider per entity, composed here. One generic subject serves both, so
    // the providers register on a shared table and the subscription is taken
    // once. Must precede the moves of ctx and signer below.
    auto& hist_registry = history_registry();
    register_workflow_instance_history_provider(hist_registry);
    register_workflow_step_history_provider(hist_registry);
    subs.push_back(ores::history::messaging::register_history_handlers(
        nats, hist_registry, "workflow", qg, ctx, signer));

    // ----------------------------------------------------------------
    // Load FSM state maps once at startup (one store read each).
    // ----------------------------------------------------------------
    const auto instance_states = service::load_fsm_states(ctx, "workflow_instance");
    const auto step_states = service::load_fsm_states(ctx, "workflow_step");

    // ----------------------------------------------------------------
    // Build workflow registry (one entry per known workflow type).
    // ----------------------------------------------------------------
    auto registry = std::make_shared<service::workflow_registry>();
    ore::workflow::register_ore_import_workflow(*registry);
    ore::workflow::register_run_configuration_import_workflow(*registry);
    reporting::workflow::register_report_execution_workflow(*registry);
    reporting::workflow::register_composite_report_workflow(*registry);
    dq::workflow::register_bundle_publish_workflow(*registry);
    ores::refdata::workflow::register_book_apply_workflow(*registry);
    reporting::workflow::register_engine_settings_apply_workflow(*registry);
    ores::refdata::workflow::register_counterparty_apply_workflow(*registry);
    ores::refdata::workflow::register_portfolio_apply_workflow(*registry);
    ores::refdata::workflow::register_curve_family_member_add_workflow(*registry);
    ores::iam::workflow::register_provision_tenant_workflow(*registry);
    ores::iam::workflow::register_tenant_setup_workflow(*registry);
    ores::iam::workflow::register_provision_party_workflow(*registry);
    ores::workflow::workflow::register_identity_workflow(*registry);

    // ----------------------------------------------------------------
    // Create the engine (shared across all engine subscriptions).
    // ----------------------------------------------------------------
    // The engine verifies the token a start request forwards, so the run is
    // attributed to the caller who asked for it; the same verifier serves the
    // query and provision handlers below.
    auto engine = std::make_shared<service::workflow_engine>(
        nats, ctx, registry, instance_states, step_states, std::optional{signer});

    // ----------------------------------------------------------------
    // Engine subscriptions (durable JetStream — survive service restarts)
    //
    // The stream is named so the subscribe reconciles the durable first: a
    // subject rename leaves a consumer whose stored filter the server will not
    // attach, and the engine would never start.
    // ----------------------------------------------------------------
    const std::string engine_stream(nats.make_stream_name("workflow"));

    subs.push_back(nats.js_queue_subscribe(
        messaging::step_completed_event::nats_subject,
        "workflow-engine-step-completed",
        qg,
        [engine](ores::nats::delivery delivery) { engine->on_step_completed(std::move(delivery)); },
        engine_stream,
        ores::service::messaging::step_max_deliver,
        ores::service::messaging::step_ack_wait));

    subs.push_back(nats.js_queue_subscribe(
        messaging::start_workflow_message::nats_subject,
        "workflow-engine-start",
        qg,
        [engine](ores::nats::delivery delivery) { engine->on_start_workflow(std::move(delivery)); },
        engine_stream,
        ores::service::messaging::step_max_deliver,
        ores::service::messaging::step_ack_wait));

    // ----------------------------------------------------------------
    // Query handler (list instances, get steps).
    // ctx and signer are copied here; they are moved into wh below.
    // ----------------------------------------------------------------
    auto qh = std::make_shared<workflow_query_handler>(
        nats, ctx, signer, instance_states, step_states, registry);

    subs.push_back(nats.queue_subscribe(
        list_workflow_instance_summaries_request::nats_subject, qg, [qh](ores::nats::message msg) {
            qh->list_instances(std::move(msg));
        }));

    subs.push_back(nats.queue_subscribe(
        get_workflow_steps_request::nats_subject, qg, [qh](ores::nats::message msg) {
            qh->get_steps(std::move(msg));
        }));

    subs.push_back(nats.queue_subscribe(
        list_workflow_definitions_request::nats_subject, qg, [qh](ores::nats::message msg) {
            qh->list_definitions(std::move(msg));
        }));

    subs.push_back(nats.queue_subscribe(
        get_step_result_request::nats_subject, qg, [qh](ores::nats::message msg) {
            qh->get_step_result(std::move(msg));
        }));

    // The claim is the engine's, because the engine holds the step's state and
    // is the one that gives the claim back. It answers a step-command delivery's
    // question before that delivery does any work.
    auto ch = std::make_shared<workflow_claim_handler>(nats, ctx, step_states);

    subs.push_back(
        nats.queue_subscribe(claim_step_request::nats_subject, qg, [ch](ores::nats::message msg) {
            ch->claim_step(std::move(msg));
        }));
    subs.push_back(nats.queue_subscribe(
        renew_step_claim_request::nats_subject, qg, [ch](ores::nats::message msg) {
            ch->renew_step_claim(std::move(msg));
        }));

    auto wh = std::make_shared<workflow_handler>(nats, ctx, std::move(signer), engine);

    // Resuming a run is the engine's work, so the handler that answers this
    // subject hands the request to the engine that holds the dispatch path.
    subs.push_back(nats.queue_subscribe(
        retry_workflow_instance_request::nats_subject, qg, [wh](ores::nats::message msg) {
            wh->retry_instance(std::move(msg));
        }));

    // ----------------------------------------------------------------
    // Service presence, and the clock that enforces step deadlines.
    // ----------------------------------------------------------------
    // A step command published to a subject whose service has died is dropped
    // by the bus in silence, so the only liveness the engine can observe is
    // the heartbeats the services publish. It keeps the last time it heard
    // from each, and a deadline failure says what it saw.
    subs.push_back(nats.queue_subscribe(
        telemetry::messaging::service_heartbeat_message::nats_subject,
        qg,
        [engine](ores::nats::message msg) {
            const auto decoded =
                ores::nats::default_wire_codec()
                    .decode<telemetry::messaging::service_heartbeat_message>(msg.data);
            if (!decoded) {
                ORES_LOG_SEV(registrar_lg(), warn)
                    << "Failed to decode a service heartbeat: " << decoded.error().what();
                return;
            }
            engine->note_service_seen(decoded->service_name, std::chrono::system_clock::now());
        }));

    // ----------------------------------------------------------------
    // Startup recovery: re-dispatch any in-progress workflow steps.
    // ----------------------------------------------------------------
    try {
        engine->recover_in_progress();
    } catch (const std::exception& e) {
        ORES_LOG_SEV(registrar_lg(), error) << "Workflow recovery failed: " << e.what();
    }

    // Recovery re-dispatches what silence left behind; the watch is what stops
    // the next silence from lasting for ever.
    engine->start_deadline_watch();

    ORES_LOG_SEV(registrar_lg(), debug)
        << "Registered " << subs.size() << " workflow message handlers.";
    return subs;
}

}
