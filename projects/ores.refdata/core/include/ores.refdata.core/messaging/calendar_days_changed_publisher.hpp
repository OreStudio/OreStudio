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
#ifndef ORES_REFDATA_CORE_MESSAGING_CALENDAR_DAYS_CHANGED_PUBLISHER_HPP
#define ORES_REFDATA_CORE_MESSAGING_CALENDAR_DAYS_CHANGED_PUBLISHER_HPP

#include "ores.nats/service/client.hpp"
#include "ores.refdata.api/messaging/calendar_materialisation_protocol.hpp"
#include "ores.refdata.core/export.hpp"
#include <cstddef>
#include <span>
#include <string>

namespace ores::refdata::messaging {

/// The most calendars one notice of changed days names.
inline constexpr std::size_t max_calendar_days_changes = 1000;

/**
 * @brief Tells the services that read calendars which days of the tenant
 * @p tenant_id changed: one notice for up to @c max_calendar_days_changes
 * calendars, and as many as @p changes needs.
 *
 * The days are already stored, so a notice that cannot be sent is logged and
 * does not fail the command that changed them.
 */
ORES_REFDATA_CORE_EXPORT void
publish_calendar_days_changed(ores::nats::service::client& nats,
                              const std::string& tenant_id,
                              std::span<const calendar_days_change> changes);

}

#endif
