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
#ifndef ORES_MARKETDATA_SERVICE_MESSAGING_SURFACE_RESOLUTION_OPERATIONS_HANDLER_HPP
#define ORES_MARKETDATA_SERVICE_MESSAGING_SURFACE_RESOLUTION_OPERATIONS_HANDLER_HPP

#include "ores.database/domain/context.hpp"
#include "ores.logging/logger.hpp"
#include "ores.marketdata.api/messaging/surface_resolution_operation_protocol.hpp"
#include "ores.marketdata.service/app/surface_resolution_record.hpp"
#include "ores.nats/domain/message.hpp"
#include "ores.nats/service/client.hpp"
#include "ores.security/jwt/jwt_authenticator.hpp"
#include "ores.service/messaging/handler_helpers.hpp"
#include "ores.service/service/request_context.hpp"
#include <exception>
#include <optional>
#include <string_view>

namespace ores::marketdata::messaging {

inline auto& surface_resolution_operations_handler_lg() {
    static auto instance =
        ores::logging::make_logger("ores.marketdata.messaging.surface_resolution_operations");
    return instance;
}

/**
 * @brief The permission that records and withdraws a party's resolutions of its surfaces.
 */
inline constexpr std::string_view surface_resolution_record_permission =
    "marketdata::surface_resolution:record";

class surface_resolution_operations_handler {
public:
    surface_resolution_operations_handler(
        ores::nats::service::client& nats,
        const ores::database::context& ctx,
        std::optional<ores::security::jwt::jwt_authenticator> verifier)
        : nats_(nats)
        , ctx_(ctx)
        , verifier_(verifier) {}

    void record(ores::nats::message msg) {
        using namespace ores::logging;
        [[maybe_unused]] const auto correlation_id = ores::service::messaging::log_handler_entry(
            surface_resolution_operations_handler_lg(), msg);
        auto req = ores::service::messaging::decode<record_surface_resolution_request>(msg);
        if (!req) {
            ORES_LOG_SEV(surface_resolution_operations_handler_lg(), warn)
                << "Failed to decode: " << msg.subject;
            ores::service::messaging::error_reply(
                nats_, msg, ores::service::error_code::bad_request);
            return;
        }
        auto req_ctx = permitted(msg);
        if (!req_ctx)
            return;

        record_surface_resolution_response resp;
        try {
            const auto result = service::app::record_surface_resolution(
                *req_ctx,
                service::app::surface_resolution_statement{.surface_kind = req->surface_kind,
                                                           .blueprint_id = req->blueprint_id,
                                                           .as_of = req->as_of,
                                                           .resolution_kind = req->resolution_kind,
                                                           .target = req->target,
                                                           .value = req->value,
                                                           .reason_code = req->reason_code,
                                                           .commentary = req->commentary});
            resp.success = result.success;
            resp.message = result.message;
            resp.id = result.id;
        } catch (const std::exception& e) {
            ORES_LOG_SEV(surface_resolution_operations_handler_lg(), error)
                << msg.subject << " failed: " << e.what();
            resp.success = false;
            resp.message = e.what();
        }
        ores::service::messaging::reply(nats_, msg, resp);
    }

    void withdraw(ores::nats::message msg) {
        using namespace ores::logging;
        [[maybe_unused]] const auto correlation_id = ores::service::messaging::log_handler_entry(
            surface_resolution_operations_handler_lg(), msg);
        auto req = ores::service::messaging::decode<withdraw_surface_resolution_request>(msg);
        if (!req) {
            ORES_LOG_SEV(surface_resolution_operations_handler_lg(), warn)
                << "Failed to decode: " << msg.subject;
            ores::service::messaging::error_reply(
                nats_, msg, ores::service::error_code::bad_request);
            return;
        }
        auto req_ctx = permitted(msg);
        if (!req_ctx)
            return;

        withdraw_surface_resolution_response resp;
        try {
            const auto result = service::app::withdraw_surface_resolution(
                *req_ctx, req->id, req->reason_code, req->commentary);
            resp.success = result.success;
            resp.message = result.message;
        } catch (const std::exception& e) {
            ORES_LOG_SEV(surface_resolution_operations_handler_lg(), error)
                << msg.subject << " failed: " << e.what();
            resp.success = false;
            resp.message = e.what();
        }
        ores::service::messaging::reply(nats_, msg, resp);
    }

private:
    /// The caller's context when it may record resolutions; otherwise the refusal is sent.
    [[nodiscard]] std::optional<ores::database::context> permitted(const ores::nats::message& msg) {
        auto req_ctx = ores::service::service::make_request_context(ctx_, msg, verifier_);
        if (!req_ctx) {
            ores::service::messaging::error_reply(nats_, msg, req_ctx.error());
            return std::nullopt;
        }
        if (!ores::service::messaging::has_permission(
                *req_ctx, std::string(surface_resolution_record_permission))) {
            ores::service::messaging::error_reply(nats_, msg, ores::service::error_code::forbidden);
            return std::nullopt;
        }
        return std::move(*req_ctx);
    }

    ores::nats::service::client& nats_;
    ores::database::context ctx_;
    std::optional<ores::security::jwt::jwt_authenticator> verifier_;
};

}

#endif
