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
#include "ores.http/routes/marketdata/publication_routes.hpp"
#include "ores.http.api/domain/http_request.hpp"
#include "ores.http.api/domain/http_response.hpp"
#include "ores.http.api/net/record_routes.hpp"
#include "ores.http.nats/forwarding.hpp"
#include "ores.marketdata.api/messaging/publication_protocol.hpp"
#include "ores.platform/time/datetime.hpp"
#include "ores.utility/codec/json_codec.hpp"
#include <boost/asio/awaitable.hpp>
#include <boost/uuid/string_generator.hpp>
#include <boost/uuid/uuid_io.hpp>
#include <algorithm>
#include <cstdint>
#include <string>
#include <string_view>
#include <vector>

namespace ores::http::routes::marketdata {

namespace {

namespace json = ores::utility::codec::json;
namespace rr = ores::http::net::record_routes;
namespace forwarding = ores::http::forwarding;
namespace marketdata_domain = ores::marketdata::domain;
namespace marketdata_messaging = ores::marketdata::messaging;

using ores::http::domain::http_request;
using ores::http::domain::http_response;
using ores::nats::service::nats_client;

}

namespace acts {

/// The most acts one read returns, which bounds a page of the screen.
constexpr std::uint32_t most_acts = 200;

/// What a read states when the address names an instant no act could name.
constexpr std::string_view malformed_instant =
    "An instant is written YYYY-MM-DD HH:MM:SSZ.";

/// What a read states when the address names something that is not an id.
constexpr std::string_view malformed_id = "The address does not name a publication.";

/// A count the address states, refused when it is not one this read accepts.
std::uint32_t count_of(const http_request& req, const std::string& name, std::uint32_t fallback) {
    const auto raw = req.get_query_param(name);
    if (raw.empty())
        return fallback;
    try {
        const auto value = std::stoul(raw);
        if (value > most_acts)
            rr::invalid("A read returns at most " + std::to_string(most_acts) + " publications.");
        return static_cast<std::uint32_t>(value);
    } catch (const std::exception&) {
        rr::invalid("The page states a whole number, more than zero.");
    }
}

/// An instant the address names, or nothing when it names none.
std::optional<std::string> instant_of(const http_request& req, const std::string& name) {
    const auto raw = rr::trimmed(req.get_query_param(name));
    if (raw.empty())
        return std::nullopt;
    try {
        ores::utility::codec::text_form<std::chrono::system_clock::time_point>::from_text(raw);
    } catch (const std::exception&) {
        rr::invalid(std::string(malformed_instant));
    }
    return raw;
}

/// The act the address names.
boost::uuids::uuid act_of(const http_request& req) {
    const auto raw = req.get_path_param("id");
    if (!rr::is_uuid(raw))
        rr::invalid(std::string(malformed_id));
    return boost::uuids::string_generator{}(raw);
}

/**
 * @brief One act as the screen reads it.
 *
 * The act's own facts and nothing of its sets: the sets are the act's items, and
 * the screen reads them from the published curves by the act's id.
 */
std::string act_json(const marketdata_domain::publication& act) {
    const auto member = [](std::string_view name, const std::string& value) {
        return "\"" + std::string(name) + "\":" + value;
    };
    const auto instant = [](const std::chrono::system_clock::time_point& at) {
        return json::write(ores::platform::time::datetime::to_iso8601_utc(at));
    };
    return rr::object_of({member("id", json::write(boost::uuids::to_string(act.id))),
                          member("partyId", json::write(boost::uuids::to_string(act.party_id))),
                          member("publishedBy", json::write(act.published_by)),
                          member("publishedAt", instant(act.published_at)),
                          member("asOf", instant(act.as_of)),
                          member("originCode", json::write(act.origin_code))});
}

}

void publication_routes::register_routes(std::shared_ptr<ores::http::net::router> router,
                                         std::shared_ptr<ores::http::openapi::endpoint_registry> registry,
                                         nats_client& session) {
    using forwarding::guarded;
    const auto add = [&](ores::http::net::route_builder builder) {
        const auto built = builder.tags({"market-data"}).auth_required().build();
        router->add_route(built);
        registry->register_route(built);
    };

    add(router->get("/api/publications")
            .catalogue("web_get_publications", "market-data", "publications", false)
            .summary("The acts of publishing, newest first")
            .description("An act is one firing of the curve sweep or one person's publish. It "
                         "states the party, the account, the instant and the market as-of once, "
                         "and the sets it moved name it.")
            .handler([&session](const http_request& req) -> boost::asio::awaitable<http_response> {
                co_return guarded<marketdata_messaging::list_publications_request>([&] {
                    marketdata_messaging::list_publications_request msg;
                    msg.offset = acts::count_of(req, "offset", 0);
                    msg.limit = acts::count_of(req, "limit", 50);
                    // The newest act first, because a person opens this screen to
                    // read what the last firing did.
                    msg.order.field = "published_at";
                    msg.order.descending = true;
                    marketdata_messaging::publications_filter filter;
                    const auto party = rr::trimmed(req.get_query_param("party"));
                    if (!party.empty()) {
                        if (!rr::is_uuid(party))
                            rr::invalid(std::string(acts::malformed_id));
                        filter.party_id = boost::uuids::string_generator{}(party);
                    }
                    if (const auto from = acts::instant_of(req, "from"))
                        filter.published_at_from = *from;
                    if (const auto to = acts::instant_of(req, "to"))
                        filter.published_at_to = *to;
                    msg.filter = filter;
                    const auto reply = forwarding::forward(req, session, msg);
                    rr::require_ok(reply.result);
                    std::vector<std::string> acts;
                    acts.reserve(reply.publications.size());
                    for (const auto& act : reply.publications)
                        acts.push_back(acts::act_json(act));
                    return http_response::json("{\"publications\":" + rr::array_of(acts) +
                                               ",\"total\":" + std::to_string(reply.total) + "}");
                });
            }));

    add(router->get("/api/publications/{id}")
            .catalogue("web_get_publication", "market-data", "publication", false)
            .summary("One act of publishing")
            .description("The act a screen opens: its party, the account that ran it, the "
                         "instant it published at and the market as-of it built its sets at.")
            .handler([&session](const http_request& req) -> boost::asio::awaitable<http_response> {
                co_return guarded<marketdata_messaging::get_publication_request>([&] {
                    marketdata_messaging::get_publication_request msg;
                    msg.key.id = acts::act_of(req);
                    const auto reply = forwarding::forward(req, session, msg);
                    rr::require_ok(reply.result);
                    if (!reply.publication)
                        rr::refuse(ores::http::domain::http_status::not_found,
                                   "not-found",
                                   "There is no such act of publishing.");
                    return http_response::json(acts::act_json(*reply.publication));
                });
            }));
}

}
