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
#ifndef ORES_COMPUTE_MESSAGING_APP_VERSION_RESOLUTION_HANDLER_HPP
#define ORES_COMPUTE_MESSAGING_APP_VERSION_RESOLUTION_HANDLER_HPP

#include "ores.compute.core/export.hpp"
#include "ores.database/domain/context.hpp"
#include "ores.logging/logger.hpp"
#include "ores.nats/domain/message.hpp"
#include "ores.nats/service/client.hpp"
#include "ores.security/jwt/jwt_authenticator.hpp"
#include <optional>

namespace ores::compute::messaging {

/**
 * @brief Serves the app version a run executes.
 *
 * The run states its pins and this service answers from them and from the
 * defaults it keeps, so the reporting component asks once and records the answer
 * on the run and its cut, and never chooses an engine of its own.
 */
class ORES_COMPUTE_CORE_EXPORT app_version_resolution_handler final {
public:
    app_version_resolution_handler(ores::nats::service::client& nats,
                                   const ores::database::context& ctx,
                                   std::optional<ores::security::jwt::jwt_authenticator> verifier)
        : nats_(nats)
        , ctx_(ctx)
        , verifier_(std::move(verifier)) {}

    /**
     * @brief Handles compute.v1.ops.resolve_app_version (request/reply).
     */
    void resolve(ores::nats::message msg);

private:
    inline static std::string_view logger_name =
        "ores.compute.messaging.app_version_resolution_handler";

    static auto& lg() {
        using namespace ores::logging;
        static auto instance = make_logger(logger_name);
        return instance;
    }

    ores::nats::service::client& nats_;
    ores::database::context ctx_;
    std::optional<ores::security::jwt::jwt_authenticator> verifier_;
};

}

#endif
