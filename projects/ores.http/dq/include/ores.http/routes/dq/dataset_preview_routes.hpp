#ifndef ORES_HTTP_ROUTES_DQ_DATASET_PREVIEW_ROUTES_HPP
#define ORES_HTTP_ROUTES_DQ_DATASET_PREVIEW_ROUTES_HPP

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
 * @brief What publishing one dataset would do, as one HTTP route.
 *
 * A dataset's own page asks two questions of one dataset: may I publish it, and
 * what stops me. The roster answers them for a bundle's members, and this
 * answers them for one dataset without reading a whole roster. It forwards to
 * the =dq.v1.ops.dataset_preview= operation the service owns.
 *
 * The route authorises nobody. The service owns =dq::datasets:read= and refuses
 * a caller without it in its own words.
 */
class dataset_preview_routes {
private:
    inline static std::string_view logger_name = "ores.http.routes.dq.dataset_preview_routes";

    static auto& lg() {
        using namespace ores::logging;
        static auto instance = make_logger(logger_name);
        return instance;
    }

public:
    /**
     * @brief Register the dataset preview route.
     *
     * @param router The router the route is added to.
     * @param registry The OpenAPI registry the route is described in.
     * @param session The client the route forwards on.
     */
    static void register_routes(std::shared_ptr<ores::http::net::router> router,
                                std::shared_ptr<ores::http::openapi::endpoint_registry> registry,
                                ores::nats::service::nats_client& session);

    /**
     * @brief GET /api/v1/dq/dataset_preview — What publishing one dataset would do.
     */
    static boost::asio::awaitable<ores::http::domain::http_response>
    handle_preview(const ores::http::domain::http_request& req,
                   ores::nats::service::nats_client& session);
};

} // namespace ores::http::routes::dq

#endif
