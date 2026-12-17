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
#ifndef ORES_SYNTHETIC_SERVICE_DERIVED_IR_PROJECTION_HANDLER_HPP
#define ORES_SYNTHETIC_SERVICE_DERIVED_IR_PROJECTION_HANDLER_HPP

#include "ores.logging/logger.hpp"
#include "ores.nats/domain/message.hpp"
#include "ores.nats/service/client.hpp"
#include "ores.platform/time/datetime.hpp"
#include "ores.security/jwt/jwt_authenticator.hpp"
#include "ores.service/messaging/handler_helpers.hpp"
#include "ores.service/service/request_context.hpp"
#include "ores.synthetic.api/feeds/derived_ir_projection.hpp"
#include "ores.synthetic.api/messaging/derived_ir_projection_protocol.hpp"
#include <chrono>
#include <expected>
#include <functional>
#include <optional>
#include <stdexcept>
#include <string>
#include <utility>

namespace ores::database {
class context;
}

namespace ores::synthetic::service {

/// How a handler reaches the source that quotes a currency.
using derived_ir_explainer = std::function<std::expected<feed::derived_ir_explanation, std::string>(
    const std::string& ccy, std::optional<std::chrono::year_month_day> as_of)>;

/**
 * @brief Answers how a currency's derived swaption surface was projected.
 *
 * The quotes are derived from public fixings and every party reads them, so a session is all the
 * read needs. A currency no source quotes, or a history too short to state a cell, is answered
 * with the reason and no cells.
 */
class derived_ir_projection_handler final {
public:
    derived_ir_projection_handler(ores::nats::service::client& nats,
                                  const ores::database::context& ctx,
                                  std::optional<ores::security::jwt::jwt_authenticator> verifier,
                                  derived_ir_explainer explain)
        : nats_(nats)
        , ctx_(ctx)
        , verifier_(std::move(verifier))
        , explain_(std::move(explain)) {}

    void get(ores::nats::message msg) {
        using namespace ores::synthetic::messaging;
        using ores::service::messaging::decode;
        using ores::service::messaging::error_reply;
        using ores::service::messaging::reply;

        if (auto session = ores::service::service::make_request_context(ctx_, msg, verifier_);
            !session) {
            error_reply(nats_, msg, session.error());
            return;
        }
        const auto req = decode<get_derived_ir_projection_request>(msg);
        if (!req || req->ccy.empty()) {
            error_reply(nats_, msg, ores::service::error_code::bad_request);
            return;
        }
        std::optional<std::chrono::year_month_day> as_of;
        if (!req->as_of.empty()) {
            try {
                as_of = ores::platform::time::datetime::from_iso8601_date(req->as_of);
            } catch (const std::invalid_argument&) {
                get_derived_ir_projection_response refused;
                refused.ccy = req->ccy;
                refused.message = "The day to replay is not a date: " + req->as_of + ".";
                reply(nats_, msg, refused);
                return;
            }
        }
        get_derived_ir_projection_response resp;
        try {
            const auto found = explain_(req->ccy, as_of);
            if (found) {
                resp = feed::derived_ir_projection_of(*found);
            } else {
                resp.message = found.error();
            }
        } catch (const std::exception& e) {
            resp.message = "The request failed. The service log says why.";
            using namespace ores::logging;
            static auto lg = make_logger("ores.synthetic.service.derived_ir_projection_handler");
            ORES_LOG_SEV(lg, error) << "get_derived_ir_projection failed: " << e.what();
        }
        resp.ccy = req->ccy;
        reply(nats_, msg, resp);
    }

private:
    ores::nats::service::client& nats_;
    const ores::database::context& ctx_;
    std::optional<ores::security::jwt::jwt_authenticator> verifier_;
    derived_ir_explainer explain_;
};
}

#endif
