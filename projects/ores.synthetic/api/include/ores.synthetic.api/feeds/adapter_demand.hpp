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
 * FOR A PARTICULAR PURPOSE. See the GNU General Public License for more details.
 *
 * You should have received a copy of the GNU General Public License along with
 * this program; if not, write to the Free Software Foundation, Inc., 51
 * Franklin Street, Fifth Floor, Boston, MA 02110-1301, USA.
 *
 */
#ifndef ORES_SYNTHETIC_API_FEEDS_ADAPTER_DEMAND_HPP
#define ORES_SYNTHETIC_API_FEEDS_ADAPTER_DEMAND_HPP

#include "ores.marketdata.api/messaging/adapter_operation_protocol.hpp"
#include "ores.synthetic.api/export.hpp"
#include <utility>

namespace ores::synthetic::feed {

/**
 * @file adapter_demand.hpp
 * @brief The demand a source holds until its loop takes it.
 *
 * A source answers a demand on the NATS thread and publishes from its own loop, so a demand that
 * arrives before the loop takes the last one is held, and the two are one demand.
 */

/**
 * @brief The demand a source holds when @p later arrives before it took @p earlier.
 *
 * The later demand states the ids, since each demand states them all. Its image does
 * not: an id is named for an image only in the demand where a party first needs it, so
 * the images of both are kept, or a party subscribing in a burst never gets its value.
 */
[[nodiscard]] ORES_SYNTHETIC_API_EXPORT marketdata::messaging::adapter_demand_request
coalesce_demands(marketdata::messaging::adapter_demand_request earlier,
                 marketdata::messaging::adapter_demand_request later);

}

#endif
