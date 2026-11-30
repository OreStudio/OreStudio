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
#ifndef ORES_MARKETDATA_SERVICE_APP_SYNTHETIC_FEED_HPP
#define ORES_MARKETDATA_SERVICE_APP_SYNTHETIC_FEED_HPP

#include "ores.database/domain/context_fwd.hpp"
#include "ores.marketdata.service/export.hpp"
#include <boost/uuid/uuid.hpp>
#include <string_view>

namespace ores::marketdata::service::app {

/**
 * @brief The provider the installation publishes its own synthetic market data under.
 *
 * The catalogue validates a feed's provider against the list it holds, and
 * 'synthetic' is not one of them: the platform's own data is published by the
 * installation, so its feeds state that provider.
 */
inline constexpr std::string_view synthetic_feed_provider = "orestudio";

/**
 * @brief The catalogue feed a synthetic source publishes under, registered if it is new.
 *
 * A synthetic feed is the party's own: the synthetic service writes it per party,
 * in a table only the installation can read, and publishes its ticks under that
 * source name. The market data catalogue holds no row for it, so the ingest calls
 * every tick an unknown source and drops it, and a surface waits for quotes that
 * never arrive.
 *
 * The row is written once per source name and returned thereafter, so a second
 * party on the same synthetic source costs a read and no write. The write is the
 * caller's context, because a route names the party that takes the feed.
 *
 * @param ctx A context that may write the catalogue: the tenant's own, or one
 * scoped to the party the feed is routed to.
 * @param source_name The source name the synthetic service publishes under.
 */
ORES_MARKETDATA_SERVICE_EXPORT boost::uuids::uuid
feed_for_synthetic_source(const ores::database::context& ctx, const std::string& source_name);

}

#endif
