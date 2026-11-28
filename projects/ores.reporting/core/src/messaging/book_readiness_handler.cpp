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
#include "ores.reporting.core/messaging/book_readiness_handler.hpp"
#include "ores.reporting.api/messaging/report_trade_market_readiness_protocol.hpp"
#include "ores.reporting.core/service/book_readiness_read_service.hpp"
#include "ores.service/messaging/handler_helpers.hpp"
#include "ores.service/service/request_context.hpp"
#include <exception>
#include <string>

namespace ores::reporting::messaging {

namespace {
inline auto& book_readiness_handler_lg() {
    static auto instance =
        ores::logging::make_logger("ores.reporting.messaging.book_readiness_handler");
    return instance;
}
}

using ores::service::messaging::decode;
using ores::service::messaging::error_reply;
using ores::service::messaging::log_handler_entry;
using ores::service::messaging::reply;
using namespace ores::logging;

void book_readiness_handler::get_book_readiness(ores::nats::message msg) {
    ORES_LOG_SEV(book_readiness_handler_lg(), debug) << "Handling " << msg.subject;
    auto ctx_expected = ores::service::service::make_request_context(ctx_, msg, verifier_);
    if (!ctx_expected) {
        error_reply(nats_, msg, ctx_expected.error());
        return;
    }
    const auto& ctx = *ctx_expected;
    [[maybe_unused]] const auto correlation_id =
        log_handler_entry(book_readiness_handler_lg(), msg, ctx.tenant_id().to_string());

    // A run's readiness is the party's own record, so the read is gated by the
    // code the generated readiness reads are gated by.
    if (!ores::service::messaging::has_permission(ctx,
                                                  "reporting::report_trade_market_readinesses:read")) {
        error_reply(nats_, msg, ores::service::error_code::forbidden);
        return;
    }

    get_report_book_readiness_response resp;
    try {
        auto req = decode<get_report_book_readiness_request>(msg);
        if (!req) {
            resp.result.outcome = ores::utility::domain::outcome::failed;
            resp.result.code = "bad_request";
            resp.result.message = "Failed to decode request.";
            reply(nats_, msg, resp);
            return;
        }
        if (req->report_instance_id.empty()) {
            resp.result.outcome = ores::utility::domain::outcome::failed;
            resp.result.code = "bad_request";
            resp.result.message = "The request names no run.";
            reply(nats_, msg, resp);
            return;
        }
        service::book_readiness_read_service svc(ctx);
        resp.books = svc.read(req->report_instance_id);
        ORES_LOG_SEV(book_readiness_handler_lg(), debug)
            << "Completed " << msg.subject << ": " << resp.books.size() << " book(s)";
        reply(nats_, msg, resp);
    } catch (const std::exception& e) {
        ORES_LOG_SEV(book_readiness_handler_lg(), error) << msg.subject << " failed: " << e.what();
        get_report_book_readiness_response failure;
        failure.result.outcome = ores::utility::domain::outcome::failed;
        failure.result.code = "internal_error";
        failure.result.message = e.what();
        reply(nats_, msg, failure);
    }
}

}
