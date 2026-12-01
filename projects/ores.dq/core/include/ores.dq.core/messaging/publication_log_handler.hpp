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
#ifndef ORES_DQ_CORE_MESSAGING_PUBLICATION_LOG_HANDLER_HPP
#define ORES_DQ_CORE_MESSAGING_PUBLICATION_LOG_HANDLER_HPP

#include "ores.database/domain/context.hpp"
#include "ores.dq.api/messaging/dataset_publications_protocol.hpp"
#include "ores.dq.api/messaging/publication_runs_protocol.hpp"
#include "ores.dq.core/export.hpp"
#include "ores.dq.core/service/publish_service.hpp"
#include "ores.logging/logger.hpp"
#include "ores.nats/domain/correlation.hpp"
#include "ores.nats/domain/message.hpp"
#include "ores.nats/service/client.hpp"
#include "ores.security/jwt/jwt_authenticator.hpp"
#include "ores.service/messaging/handler_helpers.hpp"
#include "ores.service/service/request_context.hpp"
#include <optional>
#include <string>

namespace ores::dq::messaging {

using ores::service::messaging::decode;
using ores::service::messaging::error_reply;
using ores::service::messaging::has_permission;
using ores::service::messaging::reply;

/**
 * @brief The dataset publications verb: the runs that published one dataset.
 *
 * The log is append-only and the generate-lists this entity produces state no
 * filters, so the read that a dataset's own page needs is hand-written beside
 * the =dataset_publications= operation model that declares its messages. It reads
 * one page of runs for one dataset, newest first.
 */
class publication_log_handler {
public:
    publication_log_handler(ores::nats::service::client& nats,
                            const ores::database::context& ctx,
                            std::optional<ores::security::jwt::jwt_authenticator> verifier)
        : nats_(nats)
        , ctx_(ctx)
        , verifier_(std::move(verifier)) {}

    void dataset_publications(ores::nats::message msg) {
        ORES_LOG_SEV(lg(), logging::debug) << "Handling " << msg.subject;

        auto req = decode<dataset_publications_request>(msg);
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
        if (!has_permission(ctx, "dq::publications:read")) {
            error_reply(nats_, msg, ores::service::error_code::forbidden);
            return;
        }

        dataset_publications_response resp;
        try {
            service::publish_service svc(ctx);
            resp.publications = svc.list_dataset_publications(req->dataset_code, req->instance_id);
            resp.success = true;
        } catch (const std::exception& e) {
            ORES_LOG_SEV(lg(), logging::error) << "Failed to read the publications: " << e.what();
            resp.success = false;
            resp.error_message = e.what();
        }

        reply(nats_, msg, resp);
    }

    /**
     * @brief The runs the tenant's log holds, grouped by the instance that names them.
     *
     * The log is read by two keys, and this is the one a person starts from: the
     * rows of a run share an instance, and the run is what they mean by "that
     * publish". A page of them answers the history without naming a dataset.
     */
    void publication_runs(ores::nats::message msg) {
        ORES_LOG_SEV(lg(), logging::debug) << "Handling " << msg.subject;

        auto req = decode<publication_runs_request>(msg);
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
        if (!has_permission(ctx, "dq::publications:read")) {
            error_reply(nats_, msg, ores::service::error_code::forbidden);
            return;
        }

        publication_runs_response resp;
        try {
            service::publish_service svc(ctx);
            // A page of no size asks for nothing, and a reader that asks for
            // everything takes the whole history in one answer.
            const auto limit = req->limit <= 0 ? 50 : req->limit;
            const auto offset = req->offset < 0 ? 0 : req->offset;
            resp = svc.list_publication_runs(limit, offset, req->instance_id);
        } catch (const std::exception& e) {
            ORES_LOG_SEV(lg(), logging::error) << "Failed to read the runs: " << e.what();
            resp.success = false;
            resp.error_message = e.what();
        }

        reply(nats_, msg, resp);
    }

private:
    ores::nats::service::client& nats_;

    /**
     * @brief The service's own context, held as a value and never as a reference.
     *
     * Registration receives the context as a temporary, so a reference would
     * dangle as soon as registration returns and every request would then read
     * a freed implementation. A copy costs one shared pointer increment.
     */
    ores::database::context ctx_;

    std::optional<ores::security::jwt::jwt_authenticator> verifier_;

    static ores::logging::logger_t& lg() {
        static auto instance =
            ores::logging::make_logger("ores.dq.messaging.publication_log_handler");
        return instance;
    }
};

} // namespace ores::dq::messaging

#endif
