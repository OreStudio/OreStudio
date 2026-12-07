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
#include "ores.http/routes/marketdata/produced_object_routes.hpp"
#include "ores.http.api/domain/http_request.hpp"
#include "ores.http.api/domain/http_response.hpp"
#include "ores.http.api/net/record_routes.hpp"
#include "ores.http.nats/forwarding.hpp"
#include "ores.marketdata.api/messaging/produced_object_operation_protocol.hpp"
#include "ores.utility/codec/json_codec.hpp"
#include <boost/asio/awaitable.hpp>
#include <boost/uuid/string_generator.hpp>
#include <boost/uuid/uuid_io.hpp>
#include <algorithm>
#include <array>
#include <cstdint>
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

namespace produced_objects {

/// The most rows one read returns, which is the service's own bound.
constexpr std::uint32_t most_rows = 500;

/// What a read states when the body is not the shape the screen sends.
constexpr std::string_view malformed =
    "A read of the produced objects names a party, an asset class, a kind, a health, a search, "
    "an offset and a limit of 1 to 500.";

/// The words of each filter, with the empty word that asks for all.
constexpr std::array<std::string_view, 3> asset_classes{"", "fx", "rates"};
constexpr std::array<std::string_view, 5> kinds{
    "", "curve", "fx_forward", "fx_vol_surface", "ir_vol_surface"};
constexpr std::array<std::string_view, 5> healths{"", "green", "amber", "red", "none"};

/// The body a screen sends to the list of produced objects.
struct list_body {
    std::string party_id;
    std::string asset_class;
    std::string kind;
    std::string health;
    std::string search;
    int offset{};
    int limit{50};
};

[[nodiscard]] constexpr auto wire_fields(std::type_identity<list_body>) {
    using ores::utility::codec::field;
    return ores::utility::codec::field_list{field{"party_id", &list_body::party_id},
                                            field{"asset_class", &list_body::asset_class},
                                            field{"kind", &list_body::kind},
                                            field{"health", &list_body::health},
                                            field{"search", &list_body::search},
                                            field{"offset", &list_body::offset},
                                            field{"limit", &list_body::limit}};
}

/// A word of a filter, refused when the filter does not have it.
template <std::size_t N>
std::string word_of(const std::string& value, const std::array<std::string_view, N>& words) {
    if (std::ranges::find(words, std::string_view(value)) == words.end())
        rr::invalid(std::string(malformed));
    return value;
}

/// The party the body states, refused when it is not an id.
std::string party_of(const std::string& value) {
    if (value.empty())
        return {};
    if (value.size() != 36)
        rr::invalid(std::string(malformed));
    return boost::uuids::to_string(boost::uuids::string_generator{}(value));
}

}

void produced_object_routes::register_routes(
    std::shared_ptr<ores::http::net::router> router,
    std::shared_ptr<ores::http::openapi::endpoint_registry> registry,
    nats_client& session) {
    using forwarding::guarded;
    const auto built =
        router->post("/api/marketdata/produced-objects")
            .catalogue(
                "web_post_marketdata_produced_objects", "market-data", "produced_objects", true)
            .body<produced_objects::list_body>()
            .summary("The curves, the ladders and the surfaces in use, with the health of each")
            .description("The page is the least healthy first. The counts are of the whole set "
                         "every filter but the health selects, so a screen states each health "
                         "beside the one it shows. The service reads only the kinds the session "
                         "may read.")
            .handler([&session](const http_request& req) -> boost::asio::awaitable<http_response> {
                co_return guarded<marketdata_messaging::list_produced_objects_request>([&] {
                    const auto body = rr::lenient_body_of<produced_objects::list_body>(
                        req,
                        {"party_id", "asset_class", "kind", "health", "search", "offset", "limit"},
                        std::string(produced_objects::malformed));
                    marketdata_messaging::list_produced_objects_request msg;
                    msg.party_id = produced_objects::party_of(body.party_id);
                    msg.asset_class = produced_objects::word_of(body.asset_class,
                                                                produced_objects::asset_classes);
                    msg.kind = produced_objects::word_of(body.kind, produced_objects::kinds);
                    msg.health = produced_objects::word_of(body.health, produced_objects::healths);
                    const auto search = rr::trimmed(body.search);
                    if (rr::characters_of(search) > 200)
                        rr::invalid(std::string(produced_objects::malformed));
                    msg.search = search;
                    if (body.offset < 0 || body.limit < 1 ||
                        body.limit > static_cast<int>(produced_objects::most_rows))
                        rr::invalid(std::string(produced_objects::malformed));
                    msg.offset = static_cast<std::uint32_t>(body.offset);
                    msg.limit = static_cast<std::uint32_t>(body.limit);
                    const auto reply = forwarding::forward(req, session, msg);
                    if (!reply.success)
                        rr::refuse(http::domain::http_status::unprocessable_content,
                                   "invalid-request",
                                   reply.message);
                    return http_response::json(
                        rr::object_without_members(json::write(reply), {"success", "message"}));
                });
            })
            .tags({"market-data"})
            .auth_required()
            .build();
    router->add_route(built);
    registry->register_route(built);
}

}
