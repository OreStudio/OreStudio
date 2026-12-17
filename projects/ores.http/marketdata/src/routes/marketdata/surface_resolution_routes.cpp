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
#include "ores.http/routes/marketdata/surface_resolution_routes.hpp"
#include "ores.http.api/domain/http_request.hpp"
#include "ores.http.api/domain/http_response.hpp"
#include "ores.http.api/net/record_routes.hpp"
#include "ores.http.nats/forwarding.hpp"
#include "ores.marketdata.api/messaging/ir_vol_surface_operation_protocol.hpp"
#include "ores.marketdata.api/messaging/surface_resolution_operation_protocol.hpp"
#include "ores.marketdata.api/messaging/surface_resolution_protocol.hpp"
#include "ores.platform/time/datetime.hpp"
#include "ores.utility/codec/json_codec.hpp"
#include <boost/asio/awaitable.hpp>
#include <boost/uuid/string_generator.hpp>
#include <boost/uuid/uuid_io.hpp>
#include <chrono>
#include <cmath>
#include <exception>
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

namespace surface_resolutions {

/// What a calibration or a publish states when the body is not the shape the screen sends.
constexpr std::string_view surface_malformed =
    "A surface is named by its blueprint's id and the as-of of its calibration.";

/// What a record states when the body is not the shape the screen sends.
constexpr std::string_view record_malformed =
    "A resolution names the surface kind, the blueprint, the as-of, what it does, the point it "
    "acts on when it acts on one, the mark when it states one, the reason and an explanation.";

/// What a withdrawal states when the body is not the shape the screen sends.
constexpr std::string_view withdraw_malformed =
    "A withdrawal names the resolution, the reason and an explanation.";

/// What the list states when its address does not name a blueprint and an as-of.
constexpr std::string_view list_malformed =
    "The resolutions of a calibration are listed by its blueprint's id and its as-of.";

/// The most characters of a code, such as a surface kind, a resolution kind or a reason.
constexpr std::size_t most_code = 100;

/// The most characters of an oresmd address a resolution names.
constexpr std::size_t most_target = 500;

/// The most characters of an explanation, as the screen allows.
constexpr std::size_t most_commentary = 2000;

/// The most resolutions one calibration lists: one for each point of the largest grid.
constexpr std::uint32_t most_resolutions = 500;

/// The body a screen sends to calibrate, or to send a candidate to the checker. A calibration
/// states no reason, so its route refuses one.
struct surface_body {
    std::string blueprint_id;
    std::string as_of;
    std::string reason;
};

/// The body a screen sends to record a resolution.
struct record_body {
    std::string surface_kind;
    std::string blueprint_id;
    std::string as_of;
    std::string resolution_kind;
    std::string target;
    double value{};
    std::string reason_code;
    std::string commentary;
};

/// The body a screen sends to withdraw a resolution.
struct withdraw_body {
    std::string id;
    std::string reason_code;
    std::string commentary;
};

[[nodiscard]] constexpr auto wire_fields(std::type_identity<surface_body>) {
    using ores::utility::codec::field;
    return ores::utility::codec::field_list{field{"blueprint_id", &surface_body::blueprint_id},
                                            field{"as_of", &surface_body::as_of},
                                            field{"reason", &surface_body::reason}};
}

[[nodiscard]] constexpr auto wire_fields(std::type_identity<record_body>) {
    using ores::utility::codec::field;
    return ores::utility::codec::field_list{field{"surface_kind", &record_body::surface_kind},
                                            field{"blueprint_id", &record_body::blueprint_id},
                                            field{"as_of", &record_body::as_of},
                                            field{"resolution_kind", &record_body::resolution_kind},
                                            field{"target", &record_body::target},
                                            field{"value", &record_body::value},
                                            field{"reason_code", &record_body::reason_code},
                                            field{"commentary", &record_body::commentary}};
}

[[nodiscard]] constexpr auto wire_fields(std::type_identity<withdraw_body>) {
    using ores::utility::codec::field;
    return ores::utility::codec::field_list{field{"id", &withdraw_body::id},
                                            field{"reason_code", &withdraw_body::reason_code},
                                            field{"commentary", &withdraw_body::commentary}};
}

/// An id a caller states, in its canonical form.
///
/// The length is what holds the caller to the hyphenated form: the parser alone also takes
/// braces and an id with no hyphens.
std::string id_of(const std::string& raw, std::string_view sentence) {
    const auto value = rr::trimmed(raw);
    if (value.size() != 36)
        rr::invalid(std::string(sentence));
    try {
        return boost::uuids::to_string(boost::uuids::string_generator{}(value));
    } catch (const std::exception&) {
        rr::invalid(std::string(sentence));
    }
}

/// An instant a caller states.
std::chrono::system_clock::time_point instant_of(const std::string& raw,
                                                 std::string_view sentence) {
    const auto value = rr::trimmed(raw);
    if (value.empty())
        rr::invalid(std::string(sentence));
    try {
        return ores::platform::time::datetime::from_iso8601_utc(value);
    } catch (const std::exception&) {
        rr::invalid(std::string(sentence));
    }
}

/// Text a caller must state, within the length a screen sends.
std::string text_of(const std::string& raw, std::size_t most, std::string_view sentence) {
    const auto value = rr::trimmed(raw);
    if (value.empty() || rr::characters_of(value) > most)
        rr::invalid(std::string(sentence));
    return value;
}

/// Text a caller may leave empty, within the length a screen sends.
std::string optional_text_of(const std::string& raw, std::size_t most, std::string_view sentence) {
    const auto value = rr::trimmed(raw);
    if (rr::characters_of(value) > most)
        rr::invalid(std::string(sentence));
    return value;
}

/// The answer of an act: what the service answered, or its refusal in its own words.
template <typename Reply>
http_response answer_of(const Reply& reply) {
    if (!reply.success)
        rr::refuse(
            http::domain::http_status::unprocessable_content, "invalid-request", reply.message);
    return http_response::json(
        rr::object_without_members(json::write(reply), {"success", "message"}));
}

}

void surface_resolution_routes::register_routes(
    std::shared_ptr<ores::http::net::router> router,
    std::shared_ptr<ores::http::openapi::endpoint_registry> registry,
    nats_client& session) {
    using forwarding::guarded;
    using namespace surface_resolutions;

    const auto add = [&](ores::http::net::route_builder builder) {
        const auto built = builder.tags({"market-data"}).auth_required().build();
        router->add_route(built);
        registry->register_route(built);
    };

    add(router->post("/api/ir-vol-surfaces/calibrate")
            .catalogue("web_post_ir_vol_surfaces_calibrate", "market-data", "calibrate", true)
            .body<surface_body>()
            .summary("Calibrates a party's interest rate surface into a candidate at an as-of")
            .description("Fits the blueprint's grid to its source quotes at the as-of and stores "
                         "the candidate, applying the resolutions that stand for the blueprint "
                         "and the as-of. The answer states each cell's fit, the quote the fit "
                         "misses most, the conditions the surface breaks, the cells it lacks, the "
                         "quotes a resolution left out, and the published surface a roll forward "
                         "copied. A surface already published at the as-of is refused.")
            .handler([&session](const http_request& req) -> boost::asio::awaitable<http_response> {
                co_return guarded<marketdata_messaging::calibrate_ir_vol_surface_request>([&] {
                    const auto body = rr::lenient_body_of<surface_body>(
                        req, {"blueprint_id", "as_of"}, std::string(surface_malformed));
                    marketdata_messaging::calibrate_ir_vol_surface_request msg;
                    msg.blueprint_id = id_of(body.blueprint_id, surface_malformed);
                    msg.as_of = instant_of(body.as_of, surface_malformed);
                    return answer_of(forwarding::forward(req, session, msg));
                });
            }));

    add(router->post("/api/ir-vol-surfaces/publish")
            .catalogue("web_post_ir_vol_surfaces_publish", "market-data", "publish", true)
            .body<surface_body>()
            .summary("Sends a party's interest rate surface candidate to the checker")
            .description("Raises the approval request that publishes the candidate of the "
                         "blueprint at the as-of. The surface is not published when this "
                         "answers: the answer names the request and its state, and the surface "
                         "is published when a person who is not the caller approves it.")
            .handler([&session](const http_request& req) -> boost::asio::awaitable<http_response> {
                co_return guarded<marketdata_messaging::publish_ir_vol_surface_request>([&] {
                    const auto body = rr::lenient_body_of<surface_body>(
                        req, {"blueprint_id", "as_of", "reason"}, std::string(surface_malformed));
                    marketdata_messaging::publish_ir_vol_surface_request msg;
                    msg.blueprint_id = id_of(body.blueprint_id, surface_malformed);
                    msg.as_of = instant_of(body.as_of, surface_malformed);
                    msg.reason = optional_text_of(body.reason, most_commentary, surface_malformed);
                    const auto reply = forwarding::forward(req, session, msg);
                    // A raised request that waits on the decision is the answer this act wants,
                    // so only a refusal that raised no request is a refusal.
                    if (!reply.success && reply.approval_request_id.empty())
                        rr::refuse(http::domain::http_status::unprocessable_content,
                                   "invalid-request",
                                   reply.message);
                    return http_response::json(json::write(reply));
                });
            }));

    add(router->get("/api/surface-resolutions")
            .catalogue("web_get_surface_resolutions", "market-data", "surface_resolutions", false)
            .summary("The resolutions that stand for one calibration of a surface")
            .description("Each resolution a party recorded for the blueprint at the as-of, with "
                         "what it does, the point it acts on, who recorded it, the reason and "
                         "the explanation. A withdrawn resolution is not listed; its history "
                         "keeps it.")
            .query_param("blueprint_id", "string", "", true, "The surface's blueprint")
            .query_param("as_of", "string", "", true, "The as-of of the calibration")
            .handler([&session](const http_request& req) -> boost::asio::awaitable<http_response> {
                co_return guarded<marketdata_messaging::list_surface_resolutions_request>([&] {
                    rr::refuse_unknown_params(req, {"blueprint_id", "as_of"});
                    marketdata_messaging::surface_resolutions_filter filter;
                    filter.blueprint_id = boost::uuids::string_generator{}(
                        id_of(req.get_query_param("blueprint_id"), list_malformed));
                    filter.as_of = std::chrono::floor<std::chrono::microseconds>(
                        instant_of(req.get_query_param("as_of"), list_malformed));
                    marketdata_messaging::list_surface_resolutions_request msg;
                    msg.limit = most_resolutions;
                    msg.filter = filter;
                    return http_response::json(json::write(forwarding::forward(req, session, msg)));
                });
            }));

    add(router->post("/api/surface-resolutions")
            .catalogue("web_post_surface_resolutions", "market-data", "record", true)
            .body<record_body>()
            .summary("Records how a party resolves a finding of a surface at an as-of")
            .description("The next calibration of the blueprint at the as-of applies the "
                         "resolution: an exclusion leaves out the quote it names, a roll forward "
                         "writes the last published surface again, and an override writes its "
                         "mark at the surface point it names. A point that already "
                         "carries a resolution, a reason outside the surface category, and an "
                         "empty explanation are refused.")
            .handler([&session](const http_request& req) -> boost::asio::awaitable<http_response> {
                co_return guarded<marketdata_messaging::record_surface_resolution_request>([&] {
                    const auto body =
                        rr::lenient_body_of<record_body>(req,
                                                         {"surface_kind",
                                                          "blueprint_id",
                                                          "as_of",
                                                          "resolution_kind",
                                                          "target",
                                                          "value",
                                                          "reason_code",
                                                          "commentary"},
                                                         std::string(record_malformed));
                    marketdata_messaging::record_surface_resolution_request msg;
                    msg.surface_kind = text_of(body.surface_kind, most_code, record_malformed);
                    msg.blueprint_id = id_of(body.blueprint_id, record_malformed);
                    msg.as_of = instant_of(body.as_of, record_malformed);
                    msg.resolution_kind =
                        text_of(body.resolution_kind, most_code, record_malformed);
                    msg.target = optional_text_of(body.target, most_target, record_malformed);
                    if (!std::isfinite(body.value))
                        rr::invalid(std::string(record_malformed));
                    msg.value = body.value;
                    msg.reason_code = text_of(body.reason_code, most_code, record_malformed);
                    msg.commentary = text_of(body.commentary, most_commentary, record_malformed);
                    return answer_of(forwarding::forward(req, session, msg));
                });
            }));

    add(router->post("/api/surface-resolutions/withdraw")
            .catalogue("web_post_surface_resolutions_withdraw", "market-data", "withdraw", true)
            .body<withdraw_body>()
            .summary("Withdraws a resolution, so the next calibration no longer applies it")
            .description("The resolution's history keeps who withdrew it and why. A reason "
                         "that does not apply to a withdrawal and an empty explanation are "
                         "refused.")
            .handler([&session](const http_request& req) -> boost::asio::awaitable<http_response> {
                co_return guarded<marketdata_messaging::withdraw_surface_resolution_request>([&] {
                    const auto body = rr::lenient_body_of<withdraw_body>(
                        req, {"id", "reason_code", "commentary"}, std::string(withdraw_malformed));
                    marketdata_messaging::withdraw_surface_resolution_request msg;
                    msg.id = id_of(body.id, withdraw_malformed);
                    msg.reason_code = text_of(body.reason_code, most_code, withdraw_malformed);
                    msg.commentary = text_of(body.commentary, most_commentary, withdraw_malformed);
                    return answer_of(forwarding::forward(req, session, msg));
                });
            }));
}

}
