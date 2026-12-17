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
#include "ores.trading.core/messaging/schedule_generation_handler.hpp"
#include "ores.logging/logger.hpp"
#include "ores.service/error_code.hpp"
#include "ores.service/messaging/handler_helpers.hpp"
#include "ores.service/service/request_context.hpp"
#include "ores.trading.api/messaging/schedule_generation_protocol.hpp"
#include "ores.trading.core/service/schedule_generation_service.hpp"
#include <cstdint>
#include <exception>
#include <string>
#include <utility>

namespace ores::trading::messaging {

using namespace ores::logging;
using ores::service::messaging::caller_token;
using ores::service::messaging::decode;
using ores::service::messaging::error_reply;
using ores::service::messaging::has_permission;
using ores::service::messaging::reply;

namespace {

inline auto& schedule_generation_handler_lg() {
    static auto instance = make_logger("ores.trading.messaging.schedule_generation_handler");
    return instance;
}

} // namespace

schedule_generation_handler::schedule_generation_handler(
    ores::nats::service::client& nats,
    const service::business_day_port& calendars,
    const service::index_convention_port& indexes,
    const ores::database::context& ctx,
    std::optional<ores::security::jwt::jwt_authenticator> verifier)
    : nats_(nats)
    , calendars_(calendars)
    , indexes_(indexes)
    , ctx_(ctx)
    , verifier_(std::move(verifier)) {}

void schedule_generation_handler::generate_schedules(ores::nats::message msg) {
    ORES_LOG_SEV(schedule_generation_handler_lg(), debug) << "Handling " << msg.subject;
    auto req_ctx_expected = ores::service::service::make_request_context(ctx_, msg, verifier_);
    if (!req_ctx_expected) {
        error_reply(nats_, msg, req_ctx_expected.error());
        return;
    }
    const auto& req_ctx = *req_ctx_expected;
    if (!has_permission(req_ctx, "trading::generated_schedules:write")) {
        error_reply(nats_, msg, ores::service::error_code::forbidden);
        return;
    }

    const auto req = decode<generate_schedules_request>(msg);
    if (!req) {
        ORES_LOG_SEV(schedule_generation_handler_lg(), warn) << "Failed to decode: " << msg.subject;
        error_reply(nats_, msg, ores::service::error_code::bad_request);
        return;
    }
    // The bus bounds the size of a message, so the decode above is bounded
    // too; the cap bounds the work of the engine and of the store.
    if (req->trade_ids.size() > max_schedule_generation_trades) {
        reply(nats_,
              msg,
              generate_schedules_response{.success = false,
                                          .message =
                                              "A request to generate schedules holds at most " +
                                              std::to_string(max_schedule_generation_trades) +
                                              " trades; this one holds " +
                                              std::to_string(req->trade_ids.size()) + "."});
        return;
    }

    try {
        const service::schedule_generation_service svc(req_ctx, calendars_, indexes_);
        auto result = svc.generate(req->trade_ids, caller_token(msg));

        generate_schedules_response response;
        response.success = true;
        response.schedules_written = static_cast<std::uint32_t>(result.schedules_written);
        response.dates_written = static_cast<std::uint32_t>(result.dates_written);
        response.dates_retired = static_cast<std::uint32_t>(result.dates_retired);
        response.schedules_marked_stale = static_cast<std::uint32_t>(result.schedules_marked_stale);
        response.refusals.reserve(result.refusals.size());
        for (auto& refusal : result.refusals)
            response.refusals.push_back({.trade_id = refusal.trade_id,
                                         .owner_role = std::move(refusal.owner_role),
                                         .owner_number = refusal.owner_number,
                                         .reason = std::move(refusal.reason)});
        reply(nats_, msg, response);
        ORES_LOG_SEV(schedule_generation_handler_lg(), debug) << "Completed " << msg.subject;
    } catch (const std::exception& e) {
        ORES_LOG_SEV(schedule_generation_handler_lg(), error)
            << msg.subject << " failed: " << e.what();
        reply(nats_, msg, generate_schedules_response{.success = false, .message = e.what()});
    }
}

} // namespace ores::trading::messaging
