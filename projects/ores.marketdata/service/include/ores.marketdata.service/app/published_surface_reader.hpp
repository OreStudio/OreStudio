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
#ifndef ORES_MARKETDATA_SERVICE_APP_PUBLISHED_SURFACE_READER_HPP
#define ORES_MARKETDATA_SERVICE_APP_PUBLISHED_SURFACE_READER_HPP

#include "ores.database/domain/context_fwd.hpp"
#include "ores.marketdata.api/messaging/fx_vol_surface_operation_protocol.hpp"

namespace ores::marketdata::service::app {

/**
 * @brief The wire messages are the component's, not this layer's.
 */
namespace messaging = ores::marketdata::messaging;

/**
 * @brief The published surfaces a reader finds, newest first.
 *
 * A published surface is the publish record of the approval request that
 * authorised it, so the read starts there and joins the blueprint it was fitted
 * to and the series it was written into. The points are not carried: the
 * published-surface read already answers one surface as it was published, so a
 * list states what a row needs to be chosen and a record states the rest.
 *
 * The party is named by the read rather than by a join, because a party is
 * reference data and its short code is what a person recognises.
 */
messaging::list_published_fx_vol_surfaces_response
list_published_fx_vol_surfaces(const ores::database::context& ctx,
                               const messaging::list_published_fx_vol_surfaces_request& request);

}

#endif
