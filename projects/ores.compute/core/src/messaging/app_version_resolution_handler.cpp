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
#include "ores.compute.core/messaging/app_version_resolution_handler.hpp"
#include "ores.compute.api/messaging/app_version_resolution_protocol.hpp"
#include "ores.compute.core/repository/compute_telemetry_repository.hpp"
#include "ores.compute.core/repository/host_repository.hpp"
#include "ores.compute.core/service/app_version_resolution.hpp"
#include "ores.service/messaging/handler_helpers.hpp"
#include "ores.service/service/request_context.hpp"
#include <boost/uuid/string_generator.hpp>
#include <boost/uuid/uuid_io.hpp>
#include <chrono>
#include <format>
#include <optional>
#include <stdexcept>
#include <string>

namespace ores::compute::messaging {

using namespace ores::logging;
using ores::service::messaging::decode;
using ores::service::messaging::error_reply;
using ores::service::messaging::has_permission;
using ores::service::messaging::reply;
using ores::service::service::make_request_context;

namespace {

/// The id a request states, or nothing when it states none. A malformed id throws.
std::optional<boost::uuids::uuid> id_of(const std::string& text) {
    if (text.empty())
        return std::nullopt;
    return boost::uuids::string_generator()(text);
}

/// The device a request states, or nothing when it states none. An unknown code throws.
std::optional<ores::reporting::domain::run_device> device_of(const std::string& code) {
    if (code.empty())
        return std::nullopt;
    const auto device = ores::reporting::domain::run_device_of(code);
    if (!device)
        throw std::invalid_argument(std::format("No device is named {}.", code));
    return device;
}

}

void app_version_resolution_handler::resolve(ores::nats::message msg) {
    ORES_LOG_SEV(lg(), debug) << "Handling " << msg.subject;

    const auto req = decode<resolve_app_version_request>(msg);
    if (!req) {
        error_reply(nats_, msg, ores::service::error_code::bad_request);
        return;
    }

    auto ctx_expected = make_request_context(ctx_, msg, verifier_);
    if (!ctx_expected) {
        error_reply(nats_, msg, ctx_expected.error());
        return;
    }
    const auto& ctx = *ctx_expected;
    if (!has_permission(ctx, "compute::app_versions:read") ||
        !has_permission(ctx, "compute::app_defaults:read")) {
        error_reply(nats_, msg, ores::service::error_code::forbidden);
        return;
    }

    resolve_app_version_response resp;
    try {
        // The nodes serve every tenant and belong to the system, so they are read as the service.
        const auto hosts = repository::host_repository{}.read_latest(ctx_);
        const auto samples = repository::compute_telemetry_repository{}.latest_node_samples(ctx_);
        const auto resolved = service::resolve_app_version(
            ctx,
            service::app_version_request{
                .app_id = id_of(req->app_id),
                .run_pin = id_of(req->run_pin_id),
                .definition_pin = id_of(req->definition_pin_id),
                .device = device_of(req->device),
                .preferred_device = device_of(req->preferred_device)
                                        .value_or(ores::reporting::domain::run_device::cpu),
                .gpus = service::live_gpus(hosts, samples, std::chrono::system_clock::now())});
        if (!resolved) {
            resp.message = resolved.error();
        } else {
            resp.success = true;
            resp.app_version_id = boost::uuids::to_string(resolved->version.id);
            resp.app_id = boost::uuids::to_string(resolved->version.app_id);
            resp.engine_version = resolved->version.engine_version;
            resp.wrapper_version = resolved->version.wrapper_version;
            resp.source = std::string(service::to_code(resolved->source));
            resp.device = std::string(ores::reporting::domain::to_code(resolved->device));
        }
    } catch (const std::exception& e) {
        ORES_LOG_SEV(lg(), error) << "resolve_app_version failed: " << e.what();
        resp.success = false;
        resp.message =
            "The compute service could not resolve the app version; its log holds the cause.";
    }

    reply(nats_, msg, resp);
}

}
