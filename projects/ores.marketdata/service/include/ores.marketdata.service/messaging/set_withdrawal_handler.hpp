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
 * this program; if not, write to the Free Software Foundation, Inc., 51
 * Franklin Street, Fifth Floor, Boston, MA 02110-1301, USA.
 *
 */
#ifndef ORES_MARKETDATA_SERVICE_MESSAGING_SET_WITHDRAWAL_HANDLER_HPP
#define ORES_MARKETDATA_SERVICE_MESSAGING_SET_WITHDRAWAL_HANDLER_HPP

#include "ores.database/domain/context.hpp"
#include "ores.logging/logger.hpp"
#include "ores.marketdata.api/messaging/set_withdrawal_operation_protocol.hpp"
#include "ores.marketdata.service/app/publication_lifecycle.hpp"
#include "ores.marketdata.service/app/set_withdrawal.hpp"
#include "ores.nats/domain/message.hpp"
#include "ores.nats/service/client.hpp"
#include "ores.platform/time/datetime.hpp"
#include "ores.security/jwt/jwt_authenticator.hpp"
#include "ores.service/messaging/handler_helpers.hpp"
#include "ores.service/service/request_context.hpp"
#include <exception>
#include <optional>
#include <string>

namespace ores::marketdata::messaging {

inline auto& set_withdrawal_handler_lg() {
    static auto instance = ores::logging::make_logger("ores.marketdata.messaging.set_withdrawal");
    return instance;
}

using ores::service::messaging::decode;
using ores::service::messaging::error_reply;
using ores::service::messaging::has_permission;
using ores::service::messaging::log_handler_entry;
using ores::service::messaging::reply;
using namespace ores::logging;

/**
 * @brief The act that takes a published forward set or surface out of use.
 *
 * A curve's withdrawal is served by the handler that reads curves, and it asks
 * the permission the curve's withdrawal kind names. The forward set and the
 * surface have no withdrawal kind yet, so this handler asks the permission the
 * kind's own publish names: the account that may publish a set may take one out
 * of use. When the withdrawal kinds are seeded the permission moves with them,
 * which is one line here and not a change to the apply.
 */
class set_withdrawal_handler {
public:
    set_withdrawal_handler(ores::nats::service::client& nats,
                           const ores::database::context& ctx,
                           std::optional<ores::security::jwt::jwt_authenticator> verifier)
        : nats_(nats)
        , ctx_(ctx)
        , verifier_(verifier) {}

    void withdraw(ores::nats::message msg) {
        [[maybe_unused]] const auto correlation_id =
            log_handler_entry(set_withdrawal_handler_lg(), msg);
        auto req = decode<withdraw_set_request>(msg);
        if (!req) {
            ORES_LOG_SEV(set_withdrawal_handler_lg(), warn) << "Failed to decode: " << msg.subject;
            error_reply(nats_, msg, ores::service::error_code::bad_request);
            return;
        }
        const auto kind = service::app::set_kind_of(req->kind);
        if (!kind) {
            error_reply(nats_, msg, ores::service::error_code::bad_request);
            return;
        }

        auto req_ctx_expected = ores::service::service::make_request_context(ctx_, msg, verifier_);
        if (!req_ctx_expected) {
            error_reply(nats_, msg, req_ctx_expected.error());
            return;
        }
        auto& req_ctx = *req_ctx_expected;

        std::string maker_permission;
        try {
            maker_permission =
                service::app::raise_permission_of(req_ctx, service::app::publish_kind_of(*kind));
        } catch (const std::exception& e) {
            ORES_LOG_SEV(set_withdrawal_handler_lg(), error)
                << msg.subject << " refused: " << e.what();
            error_reply(nats_, msg, ores::service::error_code::forbidden);
            return;
        }
        if (!maker_permission.empty() && !has_permission(req_ctx, maker_permission)) {
            error_reply(nats_, msg, ores::service::error_code::forbidden);
            return;
        }

        withdraw_set_response resp;
        try {
            const auto result = service::app::withdraw_set(req_ctx,
                                                           *kind,
                                                           req->publish_id,
                                                           req->reason_code,
                                                           req->comment,
                                                           req->approval_request_id);
            resp.success = result.success;
            resp.message = result.message;
            resp.publish_id = result.publish_id;
            resp.withdrawn_by = result.withdrawn_by;
            if (result.success)
                resp.withdrawn_at =
                    ores::platform::time::datetime::from_iso8601_utc(result.withdrawn_at);
        } catch (const std::exception& e) {
            ORES_LOG_SEV(set_withdrawal_handler_lg(), error)
                << msg.subject << " failed: " << e.what();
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
