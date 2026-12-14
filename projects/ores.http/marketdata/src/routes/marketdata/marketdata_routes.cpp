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
#include "ores.http/routes/marketdata/marketdata_routes.hpp"
#include "ores.http/routes/marketdata/adapter_routes.hpp"
#include "ores.http/routes/marketdata/catalogue_routes.hpp"
#include "ores.http/routes/marketdata/connectivity_routes.hpp"
#include "ores.http/routes/marketdata/curve_routes.hpp"
#include "ores.http/routes/marketdata/fixing_series_routes.hpp"
#include "ores.http/routes/marketdata/market_reads_routes.hpp"
#include "ores.http/routes/marketdata/oresmd_routes.hpp"
#include "ores.http/routes/marketdata/party_fixing_routes.hpp"
#include "ores.http/routes/marketdata/produced_object_routes.hpp"
#include "ores.http/routes/marketdata/public_rate_routes.hpp"
#include "ores.http/routes/marketdata/public_rates_views.hpp"
#include "ores.http/routes/marketdata/publication_routes.hpp"
#include "ores.http/routes/marketdata/published_set_routes.hpp"
#include "ores.http/routes/marketdata/quote_routes.hpp"
#include "ores.http/routes/marketdata/series_identity_shape_entry_routes.hpp"
#include "ores.http/routes/marketdata/series_identity_shape_entry_web_routes.hpp"
#include "ores.http/routes/marketdata/series_identity_shape_routes.hpp"
#include "ores.http/routes/marketdata/series_identity_shape_web_routes.hpp"
#include "ores.http/routes/marketdata/series_routes.hpp"
#include "ores.http/routes/marketdata/shape_fields_routes.hpp"
#include "ores.http/routes/marketdata/subscription_routes.hpp"
#include "ores.http/routes/marketdata/surface_resolution_routes.hpp"
#include "ores.http/routes/marketdata/surface_routes.hpp"

namespace ores::http::routes::marketdata {

void marketdata_routes::register_routes(
    std::shared_ptr<ores::http::net::router> router,
    std::shared_ptr<ores::http::openapi::endpoint_registry> registry,
    ores::nats::service::nats_client& session) {
    adapter_routes::register_routes(router, registry, session);
    catalogue_routes::register_routes(router, registry, session);
    connectivity_routes::register_routes(router, registry, session);
    fixing_series_routes::register_routes(router, registry, session);
    public_rates_views::register_routes(router, registry, session);
    curve_routes::register_routes(router, registry, session);
    publication_routes::register_routes(router, registry, session);
    surface_routes::register_routes(router, registry, session);
    produced_object_routes::register_routes(router, registry, session);
    published_set_routes::register_routes(router, registry, session);
    party_fixing_routes::register_routes(router, registry, session);
    surface_resolution_routes::register_routes(router, registry, session);
    oresmd_routes::register_routes(router, registry, session);
    series_routes::register_routes(router, registry, session);
    series_identity_shape_routes::register_routes(router, registry, session);
    series_identity_shape_web_routes::register_routes(router, registry, session);
    series_identity_shape_entry_routes::register_routes(router, registry, session);
    series_identity_shape_entry_web_routes::register_routes(router, registry, session);
    public_rate_routes::register_routes(router, registry, session);
    quote_routes::register_routes(router, registry, session);
    market_reads_routes::register_routes(router, registry, session);
    shape_fields_routes::register_routes(router, registry, session);
    subscription_routes::register_routes(router, registry, session);
}

}
