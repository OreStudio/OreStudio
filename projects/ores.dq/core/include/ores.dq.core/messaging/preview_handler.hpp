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
#ifndef ORES_DQ_CORE_MESSAGING_PREVIEW_HANDLER_HPP
#define ORES_DQ_CORE_MESSAGING_PREVIEW_HANDLER_HPP

#include "ores.database/domain/context.hpp"
#include "ores.dq.api/messaging/dataset_preview_protocol.hpp"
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
 * @brief The preview verb: what publishing one dataset would do.
 *
 * The answer is not the dataset's row: it is whether a dataset row names the
 * code, whether its artefact type names a subject, how many rows are staged, and
 * the level the carrying bundle publishes at. That is why the handler is
 * hand-written beside the =dataset_preview= operation model that declares its
 * messages, and why the facts are read through the service call the roster and
 * the plan already use.
 *
 * It asks for the read and not for the write: a person reads what a publish would
 * do before they are admitted to run it, and the publish answers the write
 * refusal in its own words.
 */
class preview_handler {
public:
    preview_handler(ores::nats::service::client& nats,
                    const ores::database::context& ctx,
                    std::optional<ores::security::jwt::jwt_authenticator> verifier)
        : nats_(nats)
        , ctx_(ctx)
        , verifier_(std::move(verifier)) {}

    void dataset_preview(ores::nats::message msg) {
        ORES_LOG_SEV(lg(), logging::debug) << "Handling " << msg.subject;

        auto req = decode<dataset_preview_request>(msg);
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

        dataset_preview_response resp;
        try {
            service::publish_service svc(ctx);
            resp = svc.dataset_preview(req->dataset_code);
        } catch (const std::exception& e) {
            ORES_LOG_SEV(lg(), logging::error) << "Failed to preview the dataset: " << e.what();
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
     * dangle as soon as registration returns and every request would then read a
     * freed implementation. A copy costs one shared pointer increment.
     */
    ores::database::context ctx_;

    std::optional<ores::security::jwt::jwt_authenticator> verifier_;

    static ores::logging::logger_t& lg() {
        static auto instance = ores::logging::make_logger("ores.dq.messaging.preview_handler");
        return instance;
    }
};

} // namespace ores::dq::messaging

#endif
