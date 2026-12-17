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
#include "ores.refdata.core/messaging/calendar_days_changed_publisher.hpp"
#include "ores.logging/logger.hpp"
#include "ores.nats/domain/wire_codec.hpp"
#include <algorithm>
#include <chrono>
#include <exception>

namespace ores::refdata::messaging {

namespace {

auto& calendar_days_changed_publisher_lg() {
    static auto instance =
        ores::logging::make_logger("ores.refdata.messaging.calendar_days_changed_publisher");
    return instance;
}

}

void publish_calendar_days_changed(ores::nats::service::client& nats,
                                   const std::string& tenant_id,
                                   std::span<const calendar_days_change> changes) {
    using namespace ores::logging;
    const auto changed_at = std::chrono::system_clock::now();
    for (std::size_t begin = 0; begin < changes.size(); begin += max_calendar_days_changes) {
        const auto part =
            changes.subspan(begin, std::min(max_calendar_days_changes, changes.size() - begin));
        const calendar_days_changed_event notice{.tenant_id = tenant_id,
                                                 .changed_at = changed_at,
                                                 .changes = {part.begin(), part.end()}};
        try {
            nats.publish(std::string(calendar_days_changed_event::nats_subject),
                         ores::nats::default_wire_codec().encode(notice));
        } catch (const std::exception& e) {
            ORES_LOG_SEV(calendar_days_changed_publisher_lg(), error)
                << "The notice of " << part.size() << " changed calendar(s) of tenant " << tenant_id
                << " was not sent: " << e.what();
        }
    }
}

}
