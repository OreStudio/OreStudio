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
#include "ores.http/routes/marketdata/published_set_routes.hpp"
#include "ores.http.api/domain/http_request.hpp"
#include "ores.http.api/domain/http_response.hpp"
#include "ores.http.api/net/record_routes.hpp"
#include "ores.http.nats/forwarding.hpp"
#include "ores.marketdata.api/messaging/set_withdrawal_operation_protocol.hpp"
#include "ores.utility/codec/json_codec.hpp"
#include <boost/asio/awaitable.hpp>
#include <boost/uuid/string_generator.hpp>
#include <string>
#include <string_view>

namespace ores::http::routes::marketdata {

namespace {

namespace json = ores::utility::codec::json;
namespace rr = ores::http::net::record_routes;
namespace forwarding = ores::http::forwarding;
namespace marketdata_messaging = ores::marketdata::messaging;

using ores::http::domain::http_request;
using ores::http::domain::http_response;
using ores::nats::service::nats_client;

}

namespace published_sets {

/// What a withdrawal states when the body is not the shape the screen sends.
constexpr std::string_view malformed =
    "A withdrawal names the kind of set (`forward` or `surface`), the set, why it leaves use, what "
    "to tell its readers and, when a decision stands behind it, the request that permitted it.";

/// The body a screen sends to take a published set out of use.
struct withdraw_body {
    std::string kind;
    std::string publish_id;
    std::string reason_code;
    std::string comment;
    std::string approval_request_id;
};

[[nodiscard]] constexpr auto wire_fields(std::type_identity<withdraw_body>) {
    using ores::utility::codec::field;
    return ores::utility::codec::field_list{
        field{"kind", &withdraw_body::kind},
        field{"publish_id", &withdraw_body::publish_id},
        field{"reason_code", &withdraw_body::reason_code},
        field{"comment", &withdraw_body::comment},
        field{"approval_request_id", &withdraw_body::approval_request_id}};
}

/// An id the body states, refused when it is not one.
std::string id_of(const std::string& value, bool required) {
    if (value.empty()) {
        if (required)
            rr::invalid(std::string(malformed));
        return {};
    }
    if (value.size() != 36)
        rr::invalid(std::string(malformed));
    return boost::uuids::to_string(boost::uuids::string_generator{}(value));
}

}

void published_set_routes::register_routes(
    std::shared_ptr<ores::http::net::router> router,
    std::shared_ptr<ores::http::openapi::endpoint_registry> registry,
    nats_client& session) {
    using forwarding::guarded;
    const auto add = [&](ores::http::net::route_builder builder) {
        const auto built = builder.tags({"market-data"}).auth_required().build();
        router->add_route(built);
        registry->register_route(built);
    };

    add(router->post("/api/published-sets/withdraw")
            .catalogue("web_post_published_sets_withdraw", "market-data", "withdraw", true)
            .body<published_sets::withdraw_body>()
            .summary("Takes a published forward set or surface out of use")
            .description("The set keeps its publisher and its published instant, and the record "
                         "says beside them that it left use, when, by whom and why. A set already "
                         "withdrawn, a set a later publish replaced and a set that was never "
                         "published are refused, and the refusal says which it found.")
            .handler([&session](const http_request& req) -> boost::asio::awaitable<http_response> {
                co_return guarded<marketdata_messaging::withdraw_set_request>([&] {
                    const auto body = rr::lenient_body_of<published_sets::withdraw_body>(
                        req,
                        {"kind", "publish_id", "reason_code", "comment", "approval_request_id"},
                        std::string(published_sets::malformed));
                    marketdata_messaging::withdraw_set_request msg;
                    msg.kind = rr::trimmed(body.kind);
                    if (msg.kind != "forward" && msg.kind != "surface")
                        rr::invalid(std::string(published_sets::malformed));
                    msg.publish_id = published_sets::id_of(body.publish_id, true);
                    msg.reason_code = rr::trimmed(body.reason_code);
                    if (msg.reason_code.empty() || rr::characters_of(msg.reason_code) > 100)
                        rr::invalid(std::string(published_sets::malformed));
                    msg.comment = rr::trimmed(body.comment);
                    if (rr::characters_of(msg.comment) > 500)
                        rr::invalid(std::string(published_sets::malformed));
                    msg.approval_request_id =
                        published_sets::id_of(body.approval_request_id, false);
                    const auto reply = forwarding::forward(req, session, msg);
                    if (!reply.success)
                        rr::refuse(http::domain::http_status::unprocessable_content,
                                   "invalid-request",
                                   reply.message);
                    return http_response::json(
                        rr::object_without_members(json::write(reply), {"success", "message"}));
                });
            }));
}

}
