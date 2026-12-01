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
#include "ores.reporting.core/messaging/market_readiness_handler.hpp"
#include "ores.reporting.api/messaging/report_operations_protocol.hpp"
#include "ores.reporting.core/service/market_readiness_read_service.hpp"
#include "ores.service/messaging/handler_helpers.hpp"
#include "ores.service/service/request_context.hpp"
#include <cstdint>
#include <exception>
#include <stdexcept>
#include <string>
#include <utility>
#include <vector>

namespace ores::reporting::messaging {

namespace {

inline auto& market_readiness_handler_lg() {
    static auto instance =
        ores::logging::make_logger("ores.reporting.messaging.market_readiness_handler");
    return instance;
}

}

using ores::service::messaging::decode;
using ores::service::messaging::error_reply;
using ores::service::messaging::log_handler_entry;
using ores::service::messaging::reply;
using namespace ores::logging;

void market_readiness_handler::get_market_readiness(ores::nats::message msg) {
    auto ctx_expected = ores::service::service::make_request_context(ctx_, msg, verifier_);
    if (!ctx_expected) {
        error_reply(nats_, msg, ctx_expected.error());
        return;
    }
    const auto& ctx = *ctx_expected;
    [[maybe_unused]] const auto correlation_id =
        log_handler_entry(market_readiness_handler_lg(), msg, ctx.tenant_id().to_string());

    // The answer is the fact the run's readiness rows state, so it is gated by
    // the code that states them: whoever may see what a run lost may ask what
    // the population would lose now.
    if (!ores::service::messaging::has_permission(
            ctx, "reporting::report_trade_market_readinesses:read")) {
        error_reply(nats_, msg, ores::service::error_code::forbidden);
        return;
    }

    get_market_readiness_response resp;
    const auto fail = [&](std::string code, std::string message) {
        resp.result.outcome = ores::utility::domain::outcome::failed;
        resp.result.code = std::move(code);
        resp.result.message = std::move(message);
        reply(nats_, msg, resp);
    };

    try {
        auto req = decode<get_market_readiness_request>(msg);
        if (!req)
            return fail("bad_request", "Failed to decode request.");
        if (req->book_ids.empty())
            return fail("bad_request", "The request names no book.");

        // The owners are asked with the caller's own token: a population is the
        // caller's to see, and the answer must not be read with authority the
        // person asking does not hold.
        const auto token = ores::nats::service::extract_actor_bearer(msg);
        if (token.empty())
            return fail("bad_request", "The request carries no person to read the market for.");

        service::market_readiness_read_service svc(svc_nats_.with_delegation(token));
        const auto summary =
            service::summarise_market_readiness(svc.read(req->book_ids, req->as_of));

        resp.booked = static_cast<std::int64_t>(summary.booked);
        resp.complete = static_cast<std::int64_t>(summary.complete);
        resp.excluded = static_cast<std::int64_t>(summary.excluded);
        resp.breaks.reserve(summary.breaks.size());
        for (const auto& one : summary.breaks)
            resp.breaks.push_back(market_readiness_break{
                .gap_cause = one.gap_cause,
                .remedy_code = one.remedy_code,
                .addresses = static_cast<std::int64_t>(one.addresses),
                .trades = static_cast<std::int64_t>(one.trades),
                .books = static_cast<std::int64_t>(one.books),
                .trades_freed = static_cast<std::int64_t>(one.trades_freed)});
        resp.books.reserve(summary.books.size());
        for (const auto& one : summary.books)
            resp.books.push_back(
                market_readiness_book{.book_id = one.book_id,
                                      .booked = static_cast<std::int64_t>(one.booked),
                                      .complete = static_cast<std::int64_t>(one.complete),
                                      .excluded = static_cast<std::int64_t>(one.excluded)});
        resp.trades.reserve(summary.trades.size());
        for (const auto& one : summary.trades) {
            market_readiness_trade trade{
                .book_id = one.book_id, .trade_id = one.trade_id, .complete = one.complete};
            trade.gaps.reserve(one.gaps.size());
            for (const auto& gap : one.gaps)
                trade.gaps.push_back(market_readiness_gap{.oresmd_uri = gap.oresmd_uri,
                                                          .gap_cause = gap.gap_cause,
                                                          .remedy_code = gap.remedy_code});
            resp.trades.push_back(std::move(trade));
        }
        ORES_LOG_SEV(market_readiness_handler_lg(), debug)
            << "Completed " << msg.subject << ": " << resp.complete << " of " << resp.booked
            << " trade(s) complete";
        reply(nats_, msg, resp);
    } catch (const std::invalid_argument& e) {
        fail("bad_request", e.what());
    } catch (const std::exception& e) {
        ORES_LOG_SEV(market_readiness_handler_lg(), error)
            << msg.subject << " failed: " << e.what();
        fail("internal_error", e.what());
    }
}

}
