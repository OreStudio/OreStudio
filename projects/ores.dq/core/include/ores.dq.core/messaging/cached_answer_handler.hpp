/** -*- mode: c++-ts-mode; tab-width: 4; indent-tabs-mode: nil -*-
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
#ifndef ORES_DQ_CORE_MESSAGING_CACHED_ANSWER_HANDLER_HPP
#define ORES_DQ_CORE_MESSAGING_CACHED_ANSWER_HANDLER_HPP

#include "ores.database/domain/context.hpp"
#include "ores.database/query_builder/execute.hpp"
#include "ores.dq.api/messaging/cached_answer_protocol.hpp"
#include "ores.logging/logger.hpp"
#include "ores.nats/domain/message.hpp"
#include "ores.nats/service/client.hpp"
#include "ores.platform/time/datetime.hpp"
#include "ores.security/jwt/jwt_authenticator.hpp"
#include "ores.service/messaging/handler_helpers.hpp"
#include "ores.service/service/request_context.hpp"
#include <optional>
#include <string>

namespace ores::dq::messaging {

/**
 * @brief The cached answer verb: one answer of a cache dataset, as the publisher sent it.
 *
 * A cache dataset is read by the adapter that would otherwise ask the publisher, so the read
 * is where its licence is checked: the store refuses before an answer leaves it, and the
 * refusal names the licence and its terms page. It is hand-written beside the
 * =cached_answer= operation model that declares its messages.
 *
 * Reading is what it does, so it asks for the dataset read.
 */
class cached_answer_handler {
public:
    cached_answer_handler(ores::nats::service::client& nats,
                          const ores::database::context& ctx,
                          std::optional<ores::security::jwt::jwt_authenticator> verifier)
        : nats_(nats)
        , ctx_(ctx)
        , verifier_(std::move(verifier)) {}

    void cached_answer(ores::nats::message msg) {
        using ores::service::messaging::decode;
        using ores::service::messaging::error_reply;
        using ores::service::messaging::has_permission;
        using ores::service::messaging::reply;
        using ores::platform::time::datetime;
        ORES_LOG_SEV(lg(), logging::debug) << "Handling " << msg.subject;

        auto req = decode<cached_answer_request>(msg);
        if (!req) {
            ORES_LOG_SEV(lg(), logging::warn) << "Failed to decode: " << msg.subject;
            return;
        }
        auto ctx_expected = ores::service::service::make_request_context(ctx_, msg, verifier_);
        if (!ctx_expected) {
            error_reply(nats_, msg, ctx_expected.error());
            return;
        }
        const auto& ctx = *ctx_expected;
        if (!has_permission(ctx, "dq::datasets:read")) {
            error_reply(nats_, msg, ores::service::error_code::forbidden);
            return;
        }

        cached_answer_response resp;
        try {
            const auto rows =
                ores::database::query_builder::execute_parameterized_multi_column_query(
                    ctx,
                    "select request, first_date::text, last_date::text, body, sha256 "
                    "from ores_dq_read_cached_answer_fn($1, $2::date, $3::date)",
                    {req->dataset_code,
                     datetime::to_iso8601_date(req->from),
                     datetime::to_iso8601_date(req->to)},
                    lg(),
                    "Reading a cached answer of " + req->dataset_code);
            resp.success = true;
            if (!rows.empty() && rows.front().size() >= 5) {
                const auto& row = rows.front();
                resp.found = true;
                resp.request = row[0].value_or("");
                resp.first_date = datetime::from_iso8601_date(row[1].value_or(""));
                resp.last_date = datetime::from_iso8601_date(row[2].value_or(""));
                resp.body = row[3].value_or("");
                resp.sha256 = row[4].value_or("");
            }
        } catch (const std::exception& e) {
            // A licence whose terms nobody accepted is the common refusal, and its message
            // names the licence and the page to accept it on, so it is passed on whole.
            ORES_LOG_SEV(lg(), logging::warn)
                << "Refused a cached answer of " << req->dataset_code << ": " << e.what();
            resp.success = false;
            resp.message = e.what();
        }

        reply(nats_, msg, resp);
    }

private:
    ores::nats::service::client& nats_;

    /**
     * @brief The service's own context, held as a value and never as a
     * reference: registration receives it as a temporary, so a reference would
     * dangle as soon as registration returns.
     */
    ores::database::context ctx_;

    std::optional<ores::security::jwt::jwt_authenticator> verifier_;

    static ores::logging::logger_t& lg() {
        static auto instance =
            ores::logging::make_logger("ores.dq.messaging.cached_answer_handler");
        return instance;
    }
};

}

#endif
