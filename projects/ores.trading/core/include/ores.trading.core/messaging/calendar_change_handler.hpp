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
#ifndef ORES_TRADING_CORE_MESSAGING_CALENDAR_CHANGE_HANDLER_HPP
#define ORES_TRADING_CORE_MESSAGING_CALENDAR_CHANGE_HANDLER_HPP

#include "ores.database/domain/context_fwd.hpp"
#include "ores.nats/domain/message.hpp"
#include "ores.trading.core/export.hpp"

namespace ores::trading::messaging {

/**
 * @brief Marks stale the generated schedules that a notice of changed
 * calendar days names.
 *
 * A change to the days of a tenant marks the schedules of that tenant. A
 * change to the days of the system tenant marks those of every active
 * tenant, because a tenant reads the system tenant's days of a calendar it
 * holds none of. Each tenant is marked as this service, inside that tenant.
 *
 * A notice that cannot be read, or a tenant that cannot be marked, is logged
 * and the rest go on: the notice is not redelivered.
 *
 * @param ctx The service's own context.
 */
ORES_TRADING_CORE_EXPORT void mark_stale_on_calendar_change(const ores::database::context& ctx,
                                                            ores::nats::message msg);

}

#endif
