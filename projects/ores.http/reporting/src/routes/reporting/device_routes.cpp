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
#include "ores.http/routes/reporting/device_routes.hpp"
#include "ores.http.api/domain/http_request.hpp"
#include "ores.http.api/domain/http_response.hpp"
#include "ores.http.api/net/record_routes.hpp"
#include "ores.http.nats/forwarding.hpp"
#include "ores.reporting.api/domain/run_device.hpp"
#include "ores.utility/codec/json_codec.hpp"
#include "ores.variability.api/messaging/operations_protocol.hpp"
#include "ores.variability.api/messaging/system_setting_protocol.hpp"
#include <boost/uuid/string_generator.hpp>
#include <string>

namespace ores::http::routes::reporting {

namespace {

namespace json = ores::utility::codec::json;
namespace rr = ores::http::net::record_routes;
namespace forwarding = ores::http::forwarding;
namespace variability_messaging = ores::variability::messaging;

using ores::http::domain::http_request;
using ores::http::domain::http_response;
using ores::nats::service::nats_client;
using ores::reporting::domain::run_device;
using ores::reporting::domain::run_device_of;
using ores::reporting::domain::run_device_setting;
using ores::utility::codec::field;

struct device_body final {
    std::string device;
};

constexpr auto wire_fields(std::type_identity<device_body>) {
    return ores::utility::codec::field_list{field{"device", &device_body::device}};
}

std::string party_of(const http_request& req) {
    const auto id = req.get_path_param("id");
    if (!rr::is_uuid(id))
        rr::invalid("A party is named by its id.");
    return id;
}

http_response device_answer(const std::string& device) {
    return http_response::json("{\"device\":" + json::write(device) + "}");
}

}

void device_routes::register_routes(
    std::shared_ptr<ores::http::net::router> router,
    std::shared_ptr<ores::http::openapi::endpoint_registry> registry,
    nats_client& session) {
    using forwarding::guarded;
    const auto add = [&](ores::http::net::route_builder builder) {
        const auto built = builder.tags({"reporting"}).auth_required().build();
        router->add_route(built);
        registry->register_route(built);
    };

    add(router->get("/api/reporting/parties/{id}/device")
            .catalogue("web_get_reporting_parties_id_device", "reporting", "device", false)
            .summary("The device a party's reports price on")
            .description("The answer is cpu, gpu_double or gpu_single. A party with no setting "
                         "takes its tenant's, and then cpu.")
            .handler([&session](const http_request& req) -> boost::asio::awaitable<http_response> {
                co_return guarded<variability_messaging::get_setting_request>([&] {
                    rr::refuse_unknown_params(req, {});
                    variability_messaging::get_setting_request msg;
                    msg.name = std::string(run_device_setting);
                    msg.party_id = party_of(req);
                    const auto reply = forwarding::forward(req, session, msg);
                    if (reply.result.outcome == ores::utility::domain::outcome::missing)
                        return device_answer(std::string(to_code(run_device::cpu)));
                    rr::require_done(reply.result);
                    return device_answer(reply.value);
                });
            }));

    add(router->put("/api/reporting/parties/{id}/device")
            .catalogue("web_put_reporting_parties_id_device", "reporting", "device", true)
            .body<device_body>()
            .summary("Switch the device a party's reports price on")
            .description("The next run uses the new device. A run already started keeps the one it "
                         "recorded.")
            .handler([&session](const http_request& req) -> boost::asio::awaitable<http_response> {
                co_return guarded<variability_messaging::put_system_setting_request>([&] {
                    rr::refuse_unknown_params(req, {});
                    const auto party = party_of(req);
                    const auto body =
                        rr::body_of<device_body>(req, {"device"}, "A switch names the device.");
                    if (!run_device_of(body.device))
                        rr::invalid("A device is cpu, gpu_double or gpu_single.");
                    variability_messaging::put_system_setting_request msg;
                    auto& write = msg.change.write;
                    write.name = std::string(run_device_setting);
                    write.party_id = boost::uuids::string_generator()(party);
                    write.value = body.device;
                    write.data_type = "string";
                    write.description =
                        "The device the party's reports price on: cpu, gpu_double or gpu_single.";
                    msg.change.precondition.kind = ores::utility::domain::precondition_kind::any;
                    const auto reply = forwarding::forward(req, session, msg);
                    rr::require_done(reply.result);
                    return device_answer(body.device);
                });
            }));
}

}
