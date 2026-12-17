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
#include "ores.reporting.core/messaging/run_comparison_handler.hpp"
#include "ores.reporting.api/messaging/run_comparison_protocol.hpp"
#include "ores.reporting.core/service/expected_changes_reader.hpp"
#include "ores.reporting.core/service/run_comparison_service.hpp"
#include "ores.service/messaging/handler_helpers.hpp"
#include "ores.service/service/request_context.hpp"
#include <exception>
#include <string>

namespace ores::reporting::messaging {

namespace {
inline auto& run_comparison_handler_lg() {
    static auto instance =
        ores::logging::make_logger("ores.reporting.messaging.run_comparison_handler");
    return instance;
}
}

using ores::service::messaging::decode;
using ores::service::messaging::error_reply;
using ores::service::messaging::log_handler_entry;
using ores::service::messaging::reply;
using namespace ores::logging;

void run_comparison_handler::compare_runs(ores::nats::message msg) {
    ORES_LOG_SEV(run_comparison_handler_lg(), debug) << "Handling " << msg.subject;
    auto ctx_expected = ores::service::service::make_request_context(ctx_, msg, verifier_);
    if (!ctx_expected) {
        error_reply(nats_, msg, ctx_expected.error());
        return;
    }
    const auto& ctx = *ctx_expected;
    [[maybe_unused]] const auto correlation_id =
        log_handler_entry(run_comparison_handler_lg(), msg, ctx.tenant_id().to_string());

    if (!ores::service::messaging::has_permission(ctx, "reporting::report_metrics:read")) {
        error_reply(nats_, msg, ores::service::error_code::forbidden);
        return;
    }

    try {
        auto req = decode<compare_runs_request>(msg);
        if (!req) {
            compare_runs_response resp;
            resp.result.outcome = ores::utility::domain::outcome::failed;
            resp.result.code = "bad_request";
            resp.result.message = "Failed to decode request.";
            reply(nats_, msg, resp);
            return;
        }
        service::run_comparison_service svc(ctx);
        const auto resp = svc.compare(
            *req, instance_states_.require("completed"), [this](const boost::uuids::uuid& id) {
                return service::read_expected_changes_json(svc_nats_, id);
            });
        ORES_LOG_SEV(run_comparison_handler_lg(), debug)
            << "Completed " << msg.subject << ": " << resp.rows.size() << " row(s), "
            << resp.differences.size() << " input difference(s), " << resp.classified.size()
            << " sorted difference(s)";
        reply(nats_, msg, resp);
    } catch (const std::exception& e) {
        ORES_LOG_SEV(run_comparison_handler_lg(), error) << msg.subject << " failed: " << e.what();
        compare_runs_response failure;
        failure.result.outcome = ores::utility::domain::outcome::failed;
        failure.result.code = "internal_error";
        failure.result.message = e.what();
        reply(nats_, msg, failure);
    }
}

}
