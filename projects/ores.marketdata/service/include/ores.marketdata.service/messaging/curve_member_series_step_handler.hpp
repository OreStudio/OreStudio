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
#ifndef ORES_MARKETDATA_SERVICE_MESSAGING_CURVE_MEMBER_SERIES_STEP_HANDLER_HPP
#define ORES_MARKETDATA_SERVICE_MESSAGING_CURVE_MEMBER_SERIES_STEP_HANDLER_HPP

#include "ores.database/domain/context.hpp"
#include "ores.database/service/tenant_context.hpp"
#include "ores.logging/logger.hpp"
#include "ores.marketdata.service/app/curve_member_series.hpp"
#include "ores.nats/domain/delivery.hpp"
#include "ores.nats/domain/message.hpp"
#include "ores.nats/domain/wire_codec.hpp"
#include "ores.nats/service/client.hpp"
#include "ores.refdata.api/workflow/curve_family_member_add_workflow.hpp"
#include "ores.service/messaging/workflow_helpers.hpp"
#include <boost/uuid/string_generator.hpp>
#include <exception>
#include <utility>

namespace ores::marketdata::service::messaging {

/**
 * @brief Writes a new curve family member's output series, as the first step
 * of the member add workflow.
 */
class curve_member_series_step_handler {
private:
    [[nodiscard]] static auto& lg() {
        static auto instance = ores::logging::make_logger(
            "ores.marketdata.messaging.curve_member_series_step_handler");
        return instance;
    }

public:
    curve_member_series_step_handler(ores::nats::service::client& nats,
                                     const ores::database::context& ctx)
        : nats_(nats)
        , ctx_(ctx) {}

    void write(ores::nats::delivery delivery) {
        const auto& msg = delivery.msg();
        auto wf = ores::service::messaging::workflow_step_context::from_message(nats_, msg);
        if (!wf) {
            ORES_LOG_SEV(lg(), ores::logging::warn)
                << "Ignored a command with no workflow headers: " << msg.subject;
            std::move(delivery).reject();
            return;
        }
        try {
            if (const auto cached = ores::service::messaging::check_step_idempotency(
                    nats_, wf->step_id, wf->tenant_id)) {
                ores::service::messaging::publish_step_completion(nats_,
                                                                  wf->step_id,
                                                                  wf->instance_id,
                                                                  cached->outcome,
                                                                  cached->result_json,
                                                                  cached->error_message,
                                                                  cached->log);
                std::move(delivery).commit();
                return;
            }
            const auto request =
                ores::nats::wire_codec(ores::nats::wire_format::json)
                    .decode<refdata::workflow::curve_family_member_add_request>(msg.data);
            if (!request || request->party_id.empty()) {
                wf->fail("The command names no series to write.");
                std::move(delivery).commit();
                return;
            }
            const auto tenant =
                ores::database::service::tenant_context::with_tenant(ctx_, wf->tenant_id);
            const auto party = boost::uuids::string_generator{}(request->party_id);
            const auto ctx = tenant.with_party(tenant.tenant_id(), party, {party}, "");
            app::curve_member_series::write(ctx, *request);
            wf->complete("{}");
        } catch (const std::exception& e) {
            ORES_LOG_SEV(lg(), ores::logging::error)
                << "Step " << wf->step_id << " failed: " << e.what();
            wf->fail(e.what());
        }
        std::move(delivery).commit();
    }

private:
    ores::nats::service::client& nats_;
    ores::database::context ctx_;
};

}

#endif
