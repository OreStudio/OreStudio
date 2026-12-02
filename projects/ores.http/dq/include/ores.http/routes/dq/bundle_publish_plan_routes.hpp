/** -*- mode: c++-ts-mode; tab-width: 4; indent-tabs-mode: nil -*-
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
#ifndef ORES_HTTP_ROUTES_DQ_BUNDLE_PUBLISH_PLAN_ROUTES_HPP
#define ORES_HTTP_ROUTES_DQ_BUNDLE_PUBLISH_PLAN_ROUTES_HPP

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
 * @brief The plan of a bundle publish, as one HTTP route.
 *
 * A screen has to state what a run would dispatch before it starts one: the
 * datasets, in the order the dependency closure gives them, and whether each can
 * run. The bundles' display order is not that order, and the closure adds
 * datasets the bundle does not list, so the screen cannot derive the answer from
 * the roster it already holds.
 *
 * The route authorises nobody. The service owns =dq::datasets:read= and refuses
 * a caller without it in its own words.
 */
class bundle_publish_plan_routes {
private:
    inline static std::string_view logger_name = "ores.http.routes.dq.bundle_publish_plan_routes";

    static auto& lg() {
        using namespace ores::logging;
        static auto instance = make_logger(logger_name);
        return instance;
    }

public:
    /**
     * @brief Register the bundle publish plan route.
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
