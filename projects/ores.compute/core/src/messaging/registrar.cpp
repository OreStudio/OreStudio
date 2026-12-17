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
#include "ores.compute.core/messaging/registrar.hpp"
#include "ores.compute.api/messaging/app_protocol.hpp"
#include "ores.compute.api/messaging/app_version_protocol.hpp"
#include "ores.compute.api/messaging/app_version_resolution_protocol.hpp"
#include "ores.compute.api/messaging/batch_protocol.hpp"
#include "ores.compute.api/messaging/host_protocol.hpp"
#include "ores.compute.api/messaging/platform_protocol.hpp"
#include "ores.compute.api/messaging/result_protocol.hpp"
#include "ores.compute.api/messaging/run_files_protocol.hpp"
#include "ores.compute.api/messaging/telemetry_protocol.hpp"
#include "ores.compute.api/messaging/work_protocol.hpp"
#include "ores.compute.api/messaging/workunit_protocol.hpp"
#include "ores.compute.core/messaging/app_default_registrar.hpp"
#include "ores.compute.core/messaging/app_registrar.hpp"
#include "ores.compute.core/messaging/app_version_expected_change_registrar.hpp"
#include "ores.compute.core/messaging/app_version_platform_registrar.hpp"
#include "ores.compute.core/messaging/app_version_registrar.hpp"
#include "ores.compute.core/messaging/app_version_resolution_handler.hpp"
#include "ores.compute.core/messaging/batch_registrar.hpp"
#include "ores.compute.core/messaging/claim_handler.hpp"
#include "ores.compute.core/messaging/host_registrar.hpp"
#include "ores.compute.core/messaging/platform_registrar.hpp"
#include "ores.compute.core/messaging/report_submit_handler.hpp"
#include "ores.compute.core/messaging/result_registrar.hpp"
#include "ores.compute.core/messaging/result_submit_handler.hpp"
#include "ores.compute.core/messaging/run_files_handler.hpp"
#include "ores.compute.core/messaging/telemetry_handler.hpp"
#include "ores.compute.core/messaging/work_handler.hpp"
#include "ores.compute.core/messaging/workunit_registrar.hpp"
#include "ores.reporting.api/messaging/report_operations_protocol.hpp"
#include "ores.service/messaging/step_command_stream.hpp"
#include <memory>
#include <optional>

namespace ores::compute::messaging {

std::vector<ores::nats::service::subscription>
registrar::register_handlers(ores::nats::service::client& nats,
                             const ores::database::context& ctx,
                             std::optional<ores::security::jwt::jwt_authenticator> verifier,
                             ores::nats::service::nats_client outbound_nats) {
    std::vector<ores::nats::service::subscription> subs;

    // Generated per-entity registrars (hosts, apps, app versions, the
    // app-version/platform junction, batches, workunits, results). Each wires
    // the standard CRUD surface -- list/save/delete/history -- plus the
    // per-FK list-by reads, all to the generated handler. subscription is
    // move-only, so fold each returned vector in with move iterators.
    const auto fold = [&subs](std::vector<ores::nats::service::subscription> s) {
        subs.insert(
            subs.end(), std::make_move_iterator(s.begin()), std::make_move_iterator(s.end()));
    };
    fold(register_host_handlers(nats, ctx, verifier));
    fold(register_app_handlers(nats, ctx, verifier));
    fold(register_app_version_handlers(nats, ctx, verifier));
    fold(register_app_version_platform_handlers(nats, ctx, verifier));
    fold(register_app_default_handlers(nats, ctx, verifier));
    fold(register_app_version_expected_change_handlers(nats, ctx, verifier));
    fold(register_platform_handlers(nats, ctx, verifier));
    fold(register_batch_handlers(nats, ctx, verifier));
    fold(register_workunit_handlers(nats, ctx, verifier));
    fold(register_result_handlers(nats, ctx, verifier));

    // ----------------------------------------------------------------
    // Work (heartbeat/reap)
    // ----------------------------------------------------------------
    auto wh = std::make_shared<work_handler>(ctx);
    // Fire-and-forget subjects: use plain subscribe (not queue_subscribe)
    subs.push_back(nats.subscribe(heartbeat_message::nats_subject, [wh](ores::nats::message msg) {
        wh->heartbeat(std::move(msg));
    }));
    subs.push_back(nats.subscribe(reap_work_message::nats_subject,
                                  [wh](ores::nats::message msg) { wh->reap(std::move(msg)); }));

    // Result submit: trusted wrapper nodes (no JWT, same transport trust as
    // the heartbeat). Kept out of the generated result handler, which is
    // user-session gated and regenerated on every bind.
    auto result_submit = std::make_shared<result_submit_handler>(nats, ctx);
    subs.push_back(nats.queue_subscribe(
        submit_result_request::nats_subject,
        "ores.compute.service",
        [result_submit](ores::nats::message msg) { result_submit->submit(std::move(msg)); }));

    // ----------------------------------------------------------------
    // Telemetry
    // ----------------------------------------------------------------
    auto th = std::make_shared<telemetry_handler>(nats, ctx, verifier);
    subs.push_back(nats.queue_subscribe(
        get_grid_stats_request::nats_subject,
        "ores.compute.service",
        [th](ores::nats::message msg) { th->get_grid_stats(std::move(msg)); }));
    subs.push_back(nats.queue_subscribe(
        get_grid_series_request::nats_subject,
        "ores.compute.service",
        [th](ores::nats::message msg) { th->get_grid_series(std::move(msg)); }));
    subs.push_back(nats.queue_subscribe(
        get_grid_usage_request::nats_subject,
        "ores.compute.service",
        [th](ores::nats::message msg) { th->get_grid_usage(std::move(msg)); }));
    subs.push_back(nats.queue_subscribe(
        get_node_series_request::nats_subject,
        "ores.compute.service",
        [th](ores::nats::message msg) { th->get_node_series(std::move(msg)); }));
    // The app version a run executes, from its pins and this service's defaults.
    auto avr = std::make_shared<app_version_resolution_handler>(nats, ctx, verifier);
    subs.push_back(
        nats.queue_subscribe(resolve_app_version_request::nats_subject,
                             "ores.compute.service",
                             [avr](ores::nats::message msg) { avr->resolve(std::move(msg)); }));
    // The packages one run read and wrote, which is this service's own tree.
    auto rf = std::make_shared<run_files_handler>(nats, ctx, verifier);
    subs.push_back(nats.queue_subscribe(
        list_run_files_request::nats_subject,
        "ores.compute.service",
        [rf](ores::nats::message msg) { rf->list_run_files(std::move(msg)); }));
    // A free node asks for its next job. The handler serves it from the work ledger.
    auto claims = std::make_shared<claim_handler>(nats, ctx, outbound_nats);
    subs.push_back(
        nats.queue_subscribe(claim_work_request::nats_subject,
                             "ores.compute.service",
                             [claims](ores::nats::message msg) { claims->claim(std::move(msg)); }));
    // Node sample publishes are fire-and-forget from wrapper nodes.
    subs.push_back(nats.subscribe(node_sample_message::nats_subject, [th](ores::nats::message msg) {
        th->ingest_node_sample(std::move(msg));
    }));

    // ----------------------------------------------------------------
    // Report execution: submit to compute grid (workflow step handler).
    // ----------------------------------------------------------------
    auto rsh = std::make_shared<report_submit_handler>(nats, ctx, outbound_nats);
    ores::service::messaging::step_routes routes;
    routes.on(ores::reporting::messaging::submit_compute_request::nats_subject,
              [rsh](ores::nats::delivery delivery) { rsh->submit(std::move(delivery)); });
    subs.push_back(
        ores::service::messaging::serve_step_commands(nats, "ores.compute.service", routes));

    return subs;
}

} // namespace ores::compute::messaging
