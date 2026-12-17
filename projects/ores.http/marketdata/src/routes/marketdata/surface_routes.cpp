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
#include "ores.http/routes/marketdata/surface_routes.hpp"
#include "ores.http.api/domain/http_request.hpp"
#include "ores.http.api/domain/http_response.hpp"
#include "ores.http.api/net/record_routes.hpp"
#include "ores.http.nats/forwarding.hpp"
#include "ores.marketdata.api/messaging/fx_vol_surface_operation_protocol.hpp"
#include "ores.marketdata.api/messaging/ir_vol_surface_operation_protocol.hpp"
#include "ores.platform/time/datetime.hpp"
#include "ores.utility/codec/json_codec.hpp"
#include <boost/asio/awaitable.hpp>
#include <boost/uuid/string_generator.hpp>
#include <chrono>
#include <cstdint>
#include <optional>
#include <string>
#include <string_view>
#include <vector>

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

namespace surfaces {

/// The most rows one read returns, which bounds a page of the screen.
constexpr std::uint32_t most_rows = 200;

/// The most surfaces one read names, which is a page of the produced objects.
constexpr std::size_t most_set_ids = 500;

/// What a read states when the body is not the shape the screen sends.
constexpr std::string_view malformed =
    "A published surface read names a party, a search, whether ended sets are drawn, an act, an "
    "offset and a limit of 1 to 200.";

/// The body a screen sends to read one published surface.
struct published_surface_body {
    std::string blueprint_id;
    std::string as_of;
    std::string expiry;
    std::string strike;
};

/// The body a screen sends to read one published interest rate surface.
struct published_ir_surface_body {
    std::string blueprint_id;
    std::string as_of;
    std::string expiry;
    std::string term;
};

/// The body a screen sends to the published surface list.
struct published_list_body {
    std::string party_id;
    std::string search;
    bool include_ended{};
    std::string publication_id;
    std::vector<std::string> publish_id_one_of;
    int offset{};
    int limit{50};
};

/**
 * @brief The body a screen sends read as this route's own shape.
 *
 * The fields are stated rather than inferred, so a member the screen sends that
 * this read does not know is refused instead of silently dropped.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<published_surface_body>) {
    using ores::utility::codec::field;
    return ores::utility::codec::field_list{
        field{"blueprint_id", &published_surface_body::blueprint_id},
        field{"as_of", &published_surface_body::as_of},
        field{"expiry", &published_surface_body::expiry},
        field{"strike", &published_surface_body::strike}};
}

[[nodiscard]] constexpr auto wire_fields(std::type_identity<published_ir_surface_body>) {
    using ores::utility::codec::field;
    return ores::utility::codec::field_list{
        field{"blueprint_id", &published_ir_surface_body::blueprint_id},
        field{"as_of", &published_ir_surface_body::as_of},
        field{"expiry", &published_ir_surface_body::expiry},
        field{"term", &published_ir_surface_body::term}};
}

[[nodiscard]] constexpr auto wire_fields(std::type_identity<published_list_body>) {
    using ores::utility::codec::field;
    return ores::utility::codec::field_list{
        field{"party_id", &published_list_body::party_id},
        field{"search", &published_list_body::search},
        field{"include_ended", &published_list_body::include_ended},
        field{"publication_id", &published_list_body::publication_id},
        field{"publish_id_one_of", &published_list_body::publish_id_one_of},
        field{"offset", &published_list_body::offset},
        field{"limit", &published_list_body::limit}};
}

/// An instant the body states, refused when it names none.
std::chrono::system_clock::time_point instant_of(const std::string& value,
                                                 std::string_view sentence) {
    if (value.empty())
        rr::invalid(std::string(sentence));
    try {
        return ores::platform::time::datetime::from_iso8601_utc(value);
    } catch (const std::exception&) {
        rr::invalid(std::string(sentence));
    }
    return {};
}

/// An id the body states, refused when it is not one.
std::string id_of(const std::string& value, std::string_view sentence) {
    if (value.empty())
        return {};
    if (value.size() != 36)
        rr::invalid(std::string(sentence));
    return boost::uuids::to_string(boost::uuids::string_generator{}(value));
}

/// The surfaces the body names, refused when one is not an id or there are too many.
std::vector<std::string> set_ids_of(const std::vector<std::string>& values) {
    if (values.size() > most_set_ids)
        rr::invalid(std::string(malformed));
    std::vector<std::string> ids;
    ids.reserve(values.size());
    for (const auto& value : values) {
        const auto text = rr::trimmed(value);
        if (!rr::is_uuid(text))
            rr::invalid(std::string(malformed));
        ids.push_back(text);
    }
    return ids;
}

}

void surface_routes::register_routes(
    std::shared_ptr<ores::http::net::router> router,
    std::shared_ptr<ores::http::openapi::endpoint_registry> registry,
    nats_client& session) {
    using forwarding::guarded;
    const auto add = [&](ores::http::net::route_builder builder) {
        const auto built = builder.tags({"market-data"}).auth_required().build();
        router->add_route(built);
        registry->register_route(built);
    };

    add(router->post("/api/fx-vol-surfaces/published")
            .catalogue(
                "web_post_fx_vol_surfaces_published", "market-data", "surfaces_published", true)
            .body<surfaces::published_list_body>()
            .summary("The party's published volatility surfaces, with the state each is in")
            .description("The read is the list screen's whole page: the filters and the pager are "
                         "the service's, so a screen never filters a page it was given. An act of "
                         "publishing asks for the surfaces it moved by naming itself.")
            .handler([&session](const http_request& req) -> boost::asio::awaitable<http_response> {
                co_return guarded<marketdata_messaging::list_published_fx_vol_surfaces_request>(
                    [&] {
                        const auto body = rr::lenient_body_of<surfaces::published_list_body>(
                            req,
                            {"party_id",
                             "search",
                             "include_ended",
                             "publication_id",
                             "publish_id_one_of",
                             "offset",
                             "limit"},
                            std::string(surfaces::malformed));
                        marketdata_messaging::list_published_fx_vol_surfaces_request msg;
                        msg.party_id = surfaces::id_of(body.party_id, surfaces::malformed);
                        const auto search = rr::trimmed(body.search);
                        if (rr::characters_of(search) > 200)
                            rr::invalid(std::string(surfaces::malformed));
                        msg.search = search;
                        msg.include_ended = body.include_ended;
                        msg.publish_id_one_of = surfaces::set_ids_of(body.publish_id_one_of);
                        msg.publication_id =
                            surfaces::id_of(body.publication_id, surfaces::malformed);
                        if (body.offset < 0 || body.limit < 1 ||
                            body.limit > static_cast<int>(surfaces::most_rows))
                            rr::invalid(std::string(surfaces::malformed));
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
            }));

    add(router->post("/api/fx-vol-surfaces/published-surface")
            .catalogue("web_post_fx_vol_surfaces_published_surface",
                       "market-data",
                       "published_surface",
                       true)
            .body<surfaces::published_surface_body>()
            .summary("One blueprint's published surface, exactly as it was published")
            .description(
                "The newest published set of the blueprint at or before the as-of, with its "
                "grid, its calibration error and the convention its strikes are read under. "
                "Naming an expiry reads that expiry across the strikes, and naming a strike "
                "reads that strike across the expiries.")
            .handler([&session](const http_request& req) -> boost::asio::awaitable<http_response> {
                co_return guarded<marketdata_messaging::get_published_fx_vol_surface_request>([&] {
                    const auto body = rr::lenient_body_of<surfaces::published_surface_body>(
                        req,
                        {"blueprint_id", "as_of", "expiry", "strike"},
                        std::string(surfaces::malformed));
                    marketdata_messaging::get_published_fx_vol_surface_request msg;
                    msg.blueprint_id = surfaces::id_of(body.blueprint_id, surfaces::malformed);
                    if (msg.blueprint_id.empty())
                        rr::invalid(std::string(surfaces::malformed));
                    msg.as_of = surfaces::instant_of(body.as_of, surfaces::malformed);
                    msg.expiry = rr::trimmed(body.expiry);
                    msg.strike = rr::trimmed(body.strike);
                    const auto reply = forwarding::forward(req, session, msg);
                    if (!reply.success)
                        rr::refuse(http::domain::http_status::unprocessable_content,
                                   "invalid-request",
                                   reply.message);
                    return http_response::json(
                        rr::object_without_members(json::write(reply), {"success", "message"}));
                });
            }));

    add(router->post("/api/ir-vol-surfaces/published")
            .catalogue(
                "web_post_ir_vol_surfaces_published", "market-data", "ir_surfaces_published", true)
            .body<surfaces::published_list_body>()
            .summary("The party's published interest rate surfaces, with the state each is in")
            .description("The read is the list screen's whole page: the filters and the pager "
                         "are the service's, so a screen never filters a page it was given. An "
                         "act of publishing asks for the surfaces it moved by naming itself.")
            .handler([&session](const http_request& req) -> boost::asio::awaitable<http_response> {
                co_return guarded<marketdata_messaging::list_published_ir_vol_surfaces_request>(
                    [&] {
                        const auto body = rr::lenient_body_of<surfaces::published_list_body>(
                            req,
                            {"party_id",
                             "search",
                             "include_ended",
                             "publication_id",
                             "publish_id_one_of",
                             "offset",
                             "limit"},
                            std::string(surfaces::malformed));
                        marketdata_messaging::list_published_ir_vol_surfaces_request msg;
                        msg.party_id = surfaces::id_of(body.party_id, surfaces::malformed);
                        const auto search = rr::trimmed(body.search);
                        if (rr::characters_of(search) > 200)
                            rr::invalid(std::string(surfaces::malformed));
                        msg.search = search;
                        msg.include_ended = body.include_ended;
                        msg.publish_id_one_of = surfaces::set_ids_of(body.publish_id_one_of);
                        msg.publication_id =
                            surfaces::id_of(body.publication_id, surfaces::malformed);
                        if (body.offset < 0 || body.limit < 1 ||
                            body.limit > static_cast<int>(surfaces::most_rows))
                            rr::invalid(std::string(surfaces::malformed));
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
            }));

    add(router->post("/api/ir-vol-surfaces/published-surface")
            .catalogue("web_post_ir_vol_surfaces_published_surface",
                       "market-data",
                       "ir_published_surface",
                       true)
            .body<surfaces::published_ir_surface_body>()
            .summary("One blueprint's published interest rate surface, exactly as it was published")
            .description("The newest published set of the blueprint at or before the as-of, with "
                         "its grid and the checks the fit recorded. Naming an expiry reads that "
                         "expiry across the terms, and naming a term reads that term across the "
                         "expiries.")
            .handler([&session](const http_request& req) -> boost::asio::awaitable<http_response> {
                co_return guarded<marketdata_messaging::get_published_ir_vol_surface_request>([&] {
                    const auto body = rr::lenient_body_of<surfaces::published_ir_surface_body>(
                        req,
                        {"blueprint_id", "as_of", "expiry", "term"},
                        std::string(surfaces::malformed));
                    marketdata_messaging::get_published_ir_vol_surface_request msg;
                    msg.blueprint_id = surfaces::id_of(body.blueprint_id, surfaces::malformed);
                    if (msg.blueprint_id.empty())
                        rr::invalid(std::string(surfaces::malformed));
                    msg.as_of = surfaces::instant_of(body.as_of, surfaces::malformed);
                    msg.expiry = rr::trimmed(body.expiry);
                    msg.term = rr::trimmed(body.term);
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
