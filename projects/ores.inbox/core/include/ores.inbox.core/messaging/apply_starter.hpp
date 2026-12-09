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
#ifndef ORES_INBOX_CORE_MESSAGING_APPLY_STARTER_HPP
#define ORES_INBOX_CORE_MESSAGING_APPLY_STARTER_HPP

#include "ores.database/domain/context_fwd.hpp"
#include "ores.inbox.core/service/approval_apply_start.hpp"
#include "ores.inbox.core/service/approval_lifecycle.hpp"
#include "ores.logging/logger.hpp"
#include "ores.nats/domain/headers.hpp"
#include "ores.nats/domain/message.hpp"
#include "ores.nats/domain/wire_codec.hpp"
#include "ores.nats/service/client.hpp"
#include "ores.nats/service/nats_client.hpp"
#include "ores.service/messaging/handler_helpers.hpp"
#include <boost/uuid/uuid_io.hpp>
#include <exception>
#include <string>

namespace ores::inbox::messaging {

inline auto& apply_starter_lg() {
    static auto instance = ores::logging::make_logger("ores.inbox.messaging.apply_starter");
    return instance;
}

/**
 * @brief Starts the workflow that applies an approved request, if its kind
 * names one.
 *
 * The run is attributed to the person whose message approved the request,
 * because the start forwards their token. A failure to start is logged and is
 * not the approval: the request stays approved, and the retry of the applies
 * starts it later.
 */
inline void start_apply(ores::nats::service::client& nats,
                        const ores::nats::message& msg,
                        const domain::approval_kind& kind,
                        const domain::approval_request& approved) {
    try {
        const auto start = service::apply_start_of(kind, approved, "");
        if (!start)
            return;
        nats.js_publish(
            ores::workflow::messaging::start_workflow_message::nats_subject,
            ores::nats::default_wire_codec().encode(*start),
            ores::nats::headers::with_publish_identity(
                ores::nats::service::forwarded_caller_headers(msg), start->instance_id));
    } catch (const std::exception& e) {
        ORES_LOG_SEV(apply_starter_lg(), ores::logging::error)
            << "Request " << boost::uuids::to_string(approved.id)
            << " is approved, but its apply was not started: " << e.what();
    }
}

/**
 * @brief Starts the apply of a request that a policy approved on its raise.
 *
 * A person's approval starts the apply where the decision is taken. A request
 * that a policy closes has no such decision, so the service that raised it
 * calls this after the raise. A request that waits is left alone.
 */
inline void start_apply_when_approved(ores::nats::service::client& nats,
                                      const ores::nats::message& msg,
                                      const ores::database::context& ctx,
                                      const std::string& request_id) {
    try {
        service::approval_lifecycle lifecycle(ctx);
        const auto request = lifecycle.request(request_id);
        if (!request || request->state_code != "approved")
            return;
        const auto kind = lifecycle.kind(request->kind_code);
        if (!kind)
            return;
        start_apply(nats, msg, *kind, *request);
    } catch (const std::exception& e) {
        ORES_LOG_SEV(apply_starter_lg(), ores::logging::error)
            << "Request " << request_id << " was raised, but whether to start its apply was "
            << "not read: " << e.what();
    }
}

}

#endif
