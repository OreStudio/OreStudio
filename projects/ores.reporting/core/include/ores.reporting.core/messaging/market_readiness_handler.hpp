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
#ifndef ORES_REPORTING_CORE_MESSAGING_MARKET_READINESS_HANDLER_HPP
#define ORES_REPORTING_CORE_MESSAGING_MARKET_READINESS_HANDLER_HPP

#include "ores.database/domain/context.hpp"
#include "ores.nats/domain/message.hpp"
#include "ores.nats/service/client.hpp"
#include "ores.nats/service/nats_client.hpp"
#include "ores.reporting.core/export.hpp"
#include "ores.security/jwt/jwt_authenticator.hpp"
#include <optional>

namespace ores::reporting::messaging {

/**
 * @brief Answers what the market makes of a book set's trades.
 *
 * The read composes three owners, so it is a handler of its own: trading says
 * what each trade needs, market data says whether it holds it, and this
 * component decides and states the breaks. It writes nothing, so it is the
 * question a run asks about itself, asked by a person at any time.
 */
class ORES_REPORTING_CORE_EXPORT market_readiness_handler {
public:
    market_readiness_handler(ores::nats::service::client& nats,
                             const ores::database::context& ctx,
                             ores::nats::service::nats_client svc_nats,
                             std::optional<ores::security::jwt::jwt_authenticator> verifier)
        : nats_(nats)
        , ctx_(ctx)
        , svc_nats_(std::move(svc_nats))
        , verifier_(verifier) {}

    /**
     * @brief Answers the readiness of the books the request names.
     *
     * The owners are reached with the caller's own token, so the answer is read
     * with the caller's authority and a trade the caller may not see is not
     * counted for them.
     *
     * @param msg the encoded request.
     */
    void get_market_readiness(ores::nats::message msg);

private:
    ores::nats::service::client& nats_;
    ores::database::context ctx_;
    ores::nats::service::nats_client svc_nats_;
    std::optional<ores::security::jwt::jwt_authenticator> verifier_;
};

}

#endif
