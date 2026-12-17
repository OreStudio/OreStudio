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
#ifndef ORES_HTTP_ROUTES_DQ_PUBLISH_DATASETS_ROUTES_HPP
#define ORES_HTTP_ROUTES_DQ_PUBLISH_DATASETS_ROUTES_HPP

#include "ores.http.api/domain/http_request.hpp"
#include "ores.http.api/domain/http_response.hpp"
#include "ores.http.api/net/router.hpp"
#include "ores.http.api/openapi/endpoint_registry.hpp"
#include "ores.logging/logger.hpp"
#include "ores.nats/service/nats_client.hpp"
#include <boost/asio/awaitable.hpp>
#include <memory>
#include <string_view>

namespace ores::http::routes::dq {

/**
 * @brief Publishing one dataset, as one HTTP route.
 *
 * The dataset verb is answered by the dq service and no screen could reach it: the
 * bus serves it and the browser speaks HTTP. This route forwards it and answers
 * what the service answered -- the workflow instance the run started and the
 * datasets it dispatched -- so a dataset's page can follow the run it began.
 *
 * The route states no level and accepts none. Where a run writes is decided by the
 * level of the bundle that carries the dataset, which the service derives from the
 * store; a level the caller could state would be a level a tenant could state
 * about a platform dataset.
 *
 * The route authorises nobody. The service's handler owns the write and refuses a
 * caller without =dq::datasets:write= in its own words, which is the refusal the
 * screen draws; a route that checked the permission itself would answer twice.
 */
class publish_datasets_routes {
private:
    inline static std::string_view logger_name = "ores.http.routes.dq.publish_datasets_routes";

    static auto& lg() {
        using namespace ores::logging;
        static auto instance = make_logger(logger_name);
        return instance;
    }

public:
    /**
     * @brief Register the dataset publish route.
     *
     * @param router The router the route is added to.
     * @param registry The OpenAPI registry the route is described in.
     * @param session The client the route forwards on.
     */
    static void register_routes(std::shared_ptr<ores::http::net::router> router,
                                std::shared_ptr<ores::http::openapi::endpoint_registry> registry,
                                ores::nats::service::nats_client& session);
};

}

#endif
