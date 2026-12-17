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
#ifndef ORES_REPORTING_CORE_MESSAGING_RUN_COMPARISON_HANDLER_HPP
#define ORES_REPORTING_CORE_MESSAGING_RUN_COMPARISON_HANDLER_HPP

#include "ores.database/domain/context.hpp"
#include "ores.nats/domain/message.hpp"
#include "ores.nats/service/client.hpp"
#include "ores.nats/service/nats_client.hpp"
#include "ores.reporting.core/export.hpp"
#include "ores.security/jwt/jwt_authenticator.hpp"
#include "ores.workflow.core/service/fsm_state_map.hpp"
#include <optional>
#include <utility>

namespace ores::reporting::messaging {

/**
 * @brief Answers the comparison of two report runs.
 *
 * A person asks for it through the session, so the read is gated by the code a
 * run's metrics are read under and scoped by the session's parties.
 */
class ORES_REPORTING_CORE_EXPORT run_comparison_handler {
public:
    run_comparison_handler(ores::nats::service::client& nats,
                           const ores::database::context& ctx,
                           std::optional<ores::security::jwt::jwt_authenticator> verifier,
                           ores::workflow::service::fsm_state_map instance_states,
                           ores::nats::service::nats_client svc_nats)
        : nats_(nats)
        , ctx_(ctx)
        , verifier_(std::move(verifier))
        , instance_states_(std::move(instance_states))
        , svc_nats_(std::move(svc_nats)) {}

    /**
     * @brief Answers one compare_runs_request.
     *
     * @param msg the encoded request.
     */
    void compare_runs(ores::nats::message msg);

private:
    ores::nats::service::client& nats_;
    ores::database::context ctx_;
    std::optional<ores::security::jwt::jwt_authenticator> verifier_;
    ores::workflow::service::fsm_state_map instance_states_;
    /**
     * The service's own session, which reads the candidate engine's expected
     * changes: they are the platform's rows, which a person's session of a
     * tenant does not read.
     */
    ores::nats::service::nats_client svc_nats_;
};

}

#endif
