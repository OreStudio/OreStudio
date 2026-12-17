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
#include "ores.trading.core/messaging/calendar_change_handler.hpp"
#include "ores.database/service/tenant_context.hpp"
#include "ores.logging/logger.hpp"
#include "ores.refdata.api/messaging/calendar_materialisation_protocol.hpp"
#include "ores.service/messaging/handler_helpers.hpp"
#include "ores.trading.core/service/calendar_staleness_service.hpp"
#include <exception>
#include <string>
#include <vector>

namespace ores::trading::messaging {

namespace {

auto& calendar_change_handler_lg() {
    static auto instance =
        ores::logging::make_logger("ores.trading.messaging.calendar_change_handler");
    return instance;
}

}

void mark_stale_on_calendar_change(const ores::database::context& ctx, ores::nats::message msg) {
    using namespace ores::logging;
    using ores::database::service::tenant_context;
    using ores::refdata::messaging::calendar_days_changed_event;

    const auto notice = ores::service::messaging::decode<calendar_days_changed_event>(msg);
    if (!notice) {
        ORES_LOG_SEV(calendar_change_handler_lg(), warn)
            << "A notice of changed calendar days could not be read.";
        return;
    }

    std::vector<std::string> tenants;
    try {
        tenants = notice->tenant_id == tenant_context::system_tenant_id ?
                      tenant_context::active_tenant_ids(ctx) :
                      std::vector<std::string>{notice->tenant_id};
    } catch (const std::exception& e) {
        ORES_LOG_SEV(calendar_change_handler_lg(), error)
            << "The tenants a change of calendar days reaches could not be read: " << e.what();
        return;
    }

    for (const auto& tenant_id : tenants) {
        try {
            const auto tenant = tenant_context::with_tenant(ctx, tenant_id);
            const auto acting = tenant.with_tenant(tenant.tenant_id(), tenant.service_account());
            service::calendar_staleness_service(acting).mark(*notice);
        } catch (const std::exception& e) {
            ORES_LOG_SEV(calendar_change_handler_lg(), error)
                << "The generated schedules of tenant " << tenant_id
                << " were not marked for a change of calendar days: " << e.what();
        }
    }
}

}
