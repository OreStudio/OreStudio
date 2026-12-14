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
 * FOR A PARTICULAR PURPOSE. See the GNU General Public License for more details.
 *
 * You should have received a copy of the GNU General Public License along with
 * this program; if not, write to the Free Software Foundation, Inc., 51 Franklin
 * Street, Fifth Floor, Boston, MA 02110-1301, USA.
 */
#ifndef ORES_MARKETDATA_SERVICE_MESSAGING_PRODUCED_OBJECT_OPERATIONS_HANDLER_HPP
#define ORES_MARKETDATA_SERVICE_MESSAGING_PRODUCED_OBJECT_OPERATIONS_HANDLER_HPP

#include "ores.database/domain/context.hpp"
#include "ores.logging/logger.hpp"
#include "ores.marketdata.api/messaging/produced_object_operation_protocol.hpp"
#include "ores.marketdata.service/app/derived_market_object_kind.hpp"
#include "ores.marketdata.service/app/produced_object_reader.hpp"
#include "ores.marketdata.service/app/series_source_reader.hpp"
#include "ores.nats/domain/message.hpp"
#include "ores.nats/service/client.hpp"
#include "ores.security/jwt/jwt_authenticator.hpp"
#include "ores.service/messaging/handler_helpers.hpp"
#include "ores.service/service/request_context.hpp"
#include <exception>
#include <optional>
#include <vector>

namespace ores::marketdata::messaging {

inline auto& produced_object_operations_handler_lg() {
    static auto instance =
        ores::logging::make_logger("ores.marketdata.messaging.produced_object_operations_handler");
    return instance;
}

/**
 * @brief The read of a party's produced objects with their health.
 *
 * The read composes four kinds, and each kind is read under the permission its
 * own publish records are read under. A caller is answered the kinds it may
 * read, and is refused only when it may read none. The spots the forward
 * ladders read are answered to a caller that may also read market series.
 */
class produced_object_operations_handler {
public:
    produced_object_operations_handler(
        ores::nats::service::client& nats,
        const ores::database::context& ctx,
        std::optional<ores::security::jwt::jwt_authenticator> verifier)
        : nats_(nats)
        , ctx_(ctx)
        , verifier_(verifier) {}

    void list(ores::nats::message msg) {
        using namespace ores::logging;
        using namespace ores::service::messaging;
        using ores::marketdata::service::app::derived_kind;
        [[maybe_unused]] const auto correlation_id =
            log_handler_entry(produced_object_operations_handler_lg(), msg);
        auto req_ctx = ores::service::service::make_request_context(ctx_, msg, verifier_);
        if (!req_ctx) {
            error_reply(nats_, msg, req_ctx.error());
            return;
        }
        std::vector<derived_kind> readable;
        if (has_permission(*req_ctx, "marketdata::curve_publishes:read"))
            readable.push_back(derived_kind::curve);
        if (has_permission(*req_ctx, "marketdata::fx_forward_publishes:read"))
            readable.push_back(derived_kind::fx_forward);
        if (has_permission(*req_ctx, "marketdata::fx_vol_surface_publishes:read"))
            readable.push_back(derived_kind::fx_vol_surface);
        if (has_permission(*req_ctx, "marketdata::ir_vol_surface_publishes:read"))
            readable.push_back(derived_kind::ir_vol_surface);
        if (readable.empty()) {
            error_reply(nats_, msg, ores::service::error_code::forbidden);
            return;
        }
        const auto req = decode<list_produced_objects_request>(msg);
        if (!req) {
            error_reply(nats_, msg, ores::service::error_code::bad_request);
            return;
        }
        list_produced_objects_response resp;
        try {
            resp = ores::marketdata::service::app::list_produced_objects(
                *req_ctx,
                *req,
                readable,
                has_permission(*req_ctx, "marketdata::market_series:read"));
        } catch (const std::exception& e) {
            resp.success = false;
            resp.message = e.what();
        }
        reply(nats_, msg, resp);
    }

    /**
     * @brief The sources of one series, for a caller that may read the series.
     */
    void sources(ores::nats::message msg) {
        using namespace ores::logging;
        using namespace ores::service::messaging;
        [[maybe_unused]] const auto correlation_id =
            log_handler_entry(produced_object_operations_handler_lg(), msg);
        auto req_ctx = ores::service::service::make_request_context(ctx_, msg, verifier_);
        if (!req_ctx) {
            error_reply(nats_, msg, req_ctx.error());
            return;
        }
        if (!has_permission(*req_ctx, "marketdata::market_series:read")) {
            error_reply(nats_, msg, ores::service::error_code::forbidden);
            return;
        }
        const auto req = decode<list_series_sources_request>(msg);
        if (!req) {
            error_reply(nats_, msg, ores::service::error_code::bad_request);
            return;
        }
        list_series_sources_response resp;
        try {
            resp = ores::marketdata::service::app::list_series_sources(*req_ctx, *req);
        } catch (const std::exception& e) {
            resp.success = false;
            resp.message = e.what();
        }
        reply(nats_, msg, resp);
    }

private:
    ores::nats::service::client& nats_;
    ores::database::context ctx_;
    std::optional<ores::security::jwt::jwt_authenticator> verifier_;
};

}

#endif
