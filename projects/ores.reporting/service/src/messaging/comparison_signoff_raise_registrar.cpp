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
#include "ores.reporting.service/messaging/comparison_signoff_raise_registrar.hpp"
#include "ores.database/domain/context.hpp"
#include "ores.logging/logger.hpp"
#include "ores.reporting.api/messaging/run_comparison_protocol.hpp"
#include "ores.reporting.core/service/expected_changes_reader.hpp"
#include "ores.reporting.service/service/comparison_signoff_raise.hpp"
#include "ores.service/messaging/handler_helpers.hpp"
#include "ores.service/service/request_context.hpp"
#include "ores.workflow.core/service/fsm_state_map.hpp"
#include <exception>
#include <memory>
#include <string_view>
#include <utility>

namespace ores::reporting::messaging {

namespace {

/*
 * The queue the reporting service competes on, named apart from the other
 * registrars' constants because a unity build puts them in one translation unit.
 */
constexpr std::string_view comparison_signoff_queue_group = "ores.reporting.service";

inline auto& comparison_signoff_raise_handler_lg() {
    static auto instance =
        ores::logging::make_logger("ores.reporting.messaging.comparison_signoff_raise_handler");
    return instance;
}

/*
 * Serves reporting.v1.ops.raise_comparison_signoff as the signed-in person: the
 * request is raised in the person's name, so the inbox keeps the same person
 * from deciding it.
 */
class comparison_signoff_raise_handler final {
public:
    comparison_signoff_raise_handler(ores::nats::service::client& nats,
                                     const ores::database::context& ctx,
                                     std::optional<ores::security::jwt::jwt_authenticator> verifier,
                                     ores::nats::service::nats_client svc_nats,
                                     boost::uuids::uuid completed)
        : nats_(nats)
        , ctx_(ctx)
        , verifier_(std::move(verifier))
        , svc_nats_(std::move(svc_nats))
        , completed_(completed) {}

    void raise(ores::nats::message msg) {
        using ores::utility::domain::outcome;
        ORES_LOG_SEV(comparison_signoff_raise_handler_lg(), ores::logging::debug)
            << "Handling " << msg.subject;
        auto req_ctx = ores::service::service::make_request_context(ctx_, msg, verifier_);
        if (!req_ctx) {
            ores::service::messaging::error_reply(nats_, msg, req_ctx.error());
            return;
        }
        if (!ores::service::messaging::has_permission(*req_ctx,
                                                      "reporting::comparison_signoffs:raise")) {
            ores::service::messaging::error_reply(nats_, msg, ores::service::error_code::forbidden);
            return;
        }
        auto req = ores::service::messaging::decode<raise_comparison_signoff_request>(msg);
        if (!req) {
            ores::service::messaging::error_reply(
                nats_, msg, ores::service::error_code::bad_request);
            return;
        }
        try {
            const auto answer = service::comparison_signoff_raise_service(*req_ctx, completed_)
                                    .raise(*req, [this](const boost::uuids::uuid& id) {
                                        return service::read_expected_changes_json(svc_nats_, id);
                                    });
            ORES_LOG_SEV(comparison_signoff_raise_handler_lg(), ores::logging::debug)
                << "Completed " << msg.subject << ": " << answer.result.code;
            ores::service::messaging::reply(nats_, msg, answer);
        } catch (const std::exception& e) {
            ORES_LOG_SEV(comparison_signoff_raise_handler_lg(), ores::logging::error)
                << msg.subject << " failed: " << e.what();
            raise_comparison_signoff_response failure;
            failure.result.outcome = outcome::failed;
            failure.result.code = "raise_failed";
            failure.result.message = "The sign-off could not be asked for.";
            ores::service::messaging::reply(nats_, msg, failure);
        }
    }

private:
    ores::nats::service::client& nats_;
    ores::database::context ctx_;
    std::optional<ores::security::jwt::jwt_authenticator> verifier_;
    ores::nats::service::nats_client svc_nats_;
    boost::uuids::uuid completed_;
};

}

std::vector<ores::nats::service::subscription>
comparison_signoff_raise_registrar::register_handlers(
    ores::nats::service::client& nats,
    const ores::database::context& ctx,
    std::optional<ores::security::jwt::jwt_authenticator> verifier,
    ores::nats::service::nats_client svc_nats) {
    const auto completed =
        ores::workflow::service::load_fsm_states(ctx, "report_instance_lifecycle")
            .require("completed");
    auto h = std::make_shared<comparison_signoff_raise_handler>(
        nats, ctx, std::move(verifier), std::move(svc_nats), completed);
    std::vector<ores::nats::service::subscription> subs;
    subs.push_back(
        nats.queue_subscribe(raise_comparison_signoff_request::nats_subject,
                             comparison_signoff_queue_group,
                             [h](ores::nats::message msg) { h->raise(std::move(msg)); }));
    return subs;
}

}
