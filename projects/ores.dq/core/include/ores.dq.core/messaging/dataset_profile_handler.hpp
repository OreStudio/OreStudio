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
#ifndef ORES_DQ_CORE_MESSAGING_DATASET_PROFILE_HANDLER_HPP
#define ORES_DQ_CORE_MESSAGING_DATASET_PROFILE_HANDLER_HPP

#include "ores.database/domain/context.hpp"
#include "ores.dq.api/messaging/dataset_profile_protocol.hpp"
#include "ores.dq.core/export.hpp"
#include "ores.dq.core/service/publish_service.hpp"
#include "ores.logging/logger.hpp"
#include "ores.nats/domain/message.hpp"
#include "ores.nats/service/client.hpp"
#include "ores.security/jwt/jwt_authenticator.hpp"
#include "ores.service/messaging/handler_helpers.hpp"
#include "ores.service/service/request_context.hpp"
#include <optional>

namespace ores::dq::messaging {

using ores::service::messaging::decode;
using ores::service::messaging::error_reply;
using ores::service::messaging::has_permission;
using ores::service::messaging::reply;

/**
 * @brief The profile verb: one dataset's own row and the methodology it names.
 *
 * The answer spans two records that no generated route joins, and the dataset
 * names its methodology by id, so it is hand-written beside the
 * =dataset_profile= operation model that declares its messages.
 *
 * Reading is what it does, so it asks for the dataset read and not the write the
 * publish verbs ask for.
 */
class dataset_profile_handler {
public:
    dataset_profile_handler(ores::nats::service::client& nats,
                            const ores::database::context& ctx,
                            std::optional<ores::security::jwt::jwt_authenticator> verifier)
        : nats_(nats)
        , ctx_(ctx)
        , verifier_(std::move(verifier)) {}

    void dataset_profile(ores::nats::message msg) {
        ORES_LOG_SEV(lg(), ores::logging::debug) << "Handling " << msg.subject;

        auto req = decode<dataset_profile_request>(msg);
        if (!req) {
            ORES_LOG_SEV(lg(), ores::logging::warn) << "Failed to decode: " << msg.subject;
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

        dataset_profile_response resp;
        try {
            service::publish_service svc(ctx);
            resp = svc.read_dataset_profile(req->dataset_code);
        } catch (const std::exception& e) {
            ORES_LOG_SEV(lg(), ores::logging::error) << "Failed to read the profile: " << e.what();
            resp.success = false;
            resp.error_message = e.what();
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
            ores::logging::make_logger("ores.dq.messaging.dataset_profile_handler");
        return instance;
    }
};

} // namespace ores::dq::messaging

#endif
