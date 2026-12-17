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
#include "ores.http/routes/trading/trading_routes.hpp"
#include "ores.http/routes/trading/book_routes.hpp"
#include "ores.http/routes/trading/booking_routes.hpp"
#include "ores.http/routes/trading/product_routes.hpp"
#include "ores.http/routes/trading/schedule_generation_routes.hpp"
#include "ores.http/routes/trading/structure_routes.hpp"
#include "ores.http/routes/trading/trade_read_routes.hpp"
#include "ores.http/routes/trading/trading_view_routes.hpp"

namespace ores::http::routes::trading {

void trading_routes::register_routes(
    std::shared_ptr<ores::http::net::router> router,
    std::shared_ptr<ores::http::openapi::endpoint_registry> registry,
    ores::nats::service::nats_client& session) {
    trade_read_routes::register_routes(router, registry, session);
    booking_routes::register_routes(router, registry, session);
    structure_routes::register_routes(router, registry, session);
    book_routes::register_routes(router, registry, session);
    trading_view_routes::register_routes(router, registry, session);
    product_routes::register_routes(router, registry, session);
    schedule_generation_routes::register_routes(router, registry, session);
}

}
