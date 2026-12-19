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
#include "ores.http/routes/marketdata/curve_routes.hpp"
#include "ores.http.api/domain/http_request.hpp"
#include "ores.http.api/domain/http_response.hpp"
#include "ores.http.api/net/record_routes.hpp"
#include "ores.http.nats/forwarding.hpp"
#include "ores.http/routes/marketdata/curve_blueprint_removal.hpp"
#include "ores.marketdata.api/messaging/curve_family_operations_protocol.hpp"
#include "ores.marketdata.api/messaging/fx_forward_operation_protocol.hpp"
#include "ores.marketdata.api/messaging/market_series_protocol.hpp"
#include "ores.marketdata.api/messaging/operations_protocol.hpp"
#include "ores.marketdata.api/messaging/published_curves_operations_protocol.hpp"
#include "ores.refdata.api/messaging/ir_curve_bootstrap_config_protocol.hpp"
#include "ores.utility/codec/json_codec.hpp"
#include "ores.utility/codec/text_form.hpp"
#include <boost/asio/awaitable.hpp>
#include <boost/uuid/string_generator.hpp>
#include <boost/uuid/uuid_io.hpp>
#include <algorithm>
#include <chrono>
#include <cstddef>
#include <cstdint>
#include <optional>
#include <string>
#include <string_view>
#include <type_traits>
#include <utility>
#include <vector>

namespace ores::http::routes::marketdata {

namespace {

namespace json = ores::utility::codec::json;
namespace rr = ores::http::net::record_routes;
namespace forwarding = ores::http::forwarding;
namespace marketdata_domain = ores::marketdata::domain;
namespace marketdata_messaging = ores::marketdata::messaging;
namespace refdata_messaging = ores::refdata::messaging;

using ores::http::domain::http_request;
using ores::http::domain::http_response;
using ores::http::domain::http_status;
using ores::nats::service::nats_client;

/// The unit's own helpers and bodies, named apart from the other units that
/// build into one translation unit with it.
namespace curves {

/// The most instants one evolution may state, so a request cannot ask for an
/// unbounded matrix.
constexpr std::size_t most_instants = 500;

/// The most fields an identity may state.
constexpr std::size_t most_fields = 20;

/// The most coordinates a node may state, which is the widest shape.
constexpr std::size_t most_coordinates = 8;

/// The most series one read of a party's catalogue asks for, which is the
/// server's page.
constexpr std::uint32_t series_page = 200;

/// The most pages of series one read asks for, so a server that ignored the
/// offset cannot hold the route.
constexpr std::uint32_t series_pages = 50;

/// The instant the server ignores, stated where a set of instants replaces the
/// range.
const auto no_instant = std::chrono::system_clock::time_point{};

/// What a route states when the body is not the shape the screen sends.
constexpr std::string_view malformed = "A curve route states the body this screen sends.";

/// What a route states when an instant is not one.
constexpr std::string_view bad_instant = "An instant is written YYYY-MM-DD HH:MM:SSZ.";

/// What a route states when a range ends before it starts.
constexpr std::string_view backwards = "The range ends before it starts.";
/// A publication window whose end is before its start names no run.
constexpr std::string_view window_backwards = "The publication window ends before it starts.";

/// What an evolution states when it names no instant at all.
constexpr std::string_view no_range = "State the instants, or state both ends of the range.";

/// The typed identity of a curve, which is what every read of one takes.
struct curve_identity {
    std::string asset;
    std::string scope;
    std::string instrument_type;
    std::string quote_type;
    std::string party_id;
    std::string provider_code;
    std::vector<marketdata_messaging::series_identity_field> fields;
};

struct identity_body {
    curve_identity series_identity;
};

struct series_list_body {
    std::string party_id;
};

struct series_by_body {
    std::vector<std::string> ids;
};

struct key_point_body {
    curve_identity series_identity;
    std::vector<std::string> coordinates;
    std::string value;
    std::string change_reason_code;
    std::string change_commentary;
};

struct clear_point_body {
    curve_identity series_identity;
    std::vector<std::string> coordinates;
};

struct snapshot_body {
    curve_identity series_identity;
    bool include_provenance{};
};

struct slice_body {
    curve_identity series_identity;
    std::string component_field;
    std::string component_value;
    std::string from_instant;
    std::string to_instant;
};

struct evolution_body {
    curve_identity series_identity;
    std::optional<std::string> from_instant;
    std::optional<std::string> to_instant;
    std::vector<std::string> instants;
};

struct compute_body {
    std::string bootstrap_config_id;
    std::string as_of;
};

/// The most sets one read names, which is a page of the produced objects.
constexpr std::size_t most_set_ids = 500;

struct published_list_body {
    std::string party_id;
    std::string search;
    bool include_candidates{};
    bool include_ended{};
    std::vector<std::string> request_id_one_of;
    std::vector<std::string> publish_id_one_of;
    std::optional<std::string> published_from;
    std::optional<std::string> published_to;
    std::string publication_id;
    int offset{};
    int limit{50};
};

struct published_sets_body {
    std::string series_id;
    int limit{5};
    bool include_candidates{true};
};

struct ladder_body {
    std::string pair_code;
    std::string as_of;
};

struct withdraw_body {
    std::string publish_id;
    std::string reason_code;
    std::string comment;
    std::string approval_request_id;
};

/// A party's curve families in one currency, or every currency the party holds
/// when none is stated.
struct families_body {
    std::string currency_code;
    std::string party_id;
};

struct check_member_body {
    std::string party_id;
    std::string anchor_config_id;
    std::string source_config_id;
};

struct add_member_body {
    std::string party_id;
    std::string anchor_config_id;
    std::string source_config_id;
    std::string name;
    rr::stated_intent intent;
};

struct remove_member_body {
    std::string config_id;
    rr::stated_intent intent;
};

[[nodiscard]] constexpr auto wire_fields(std::type_identity<curve_identity>) {
    using ores::utility::codec::field;
    return ores::utility::codec::field_list{
        field{"asset", &curve_identity::asset},
        field{"scope", &curve_identity::scope},
        field{"instrument_type", &curve_identity::instrument_type},
        field{"quote_type", &curve_identity::quote_type},
        field{"party_id", &curve_identity::party_id},
        field{"provider_code", &curve_identity::provider_code},
        field{"fields", &curve_identity::fields}};
}

[[nodiscard]] constexpr auto wire_fields(std::type_identity<identity_body>) {
    using ores::utility::codec::field;
    return ores::utility::codec::field_list{
        field{"series_identity", &identity_body::series_identity}};
}

[[nodiscard]] constexpr auto wire_fields(std::type_identity<series_list_body>) {
    using ores::utility::codec::field;
    return ores::utility::codec::field_list{field{"party_id", &series_list_body::party_id}};
}

[[nodiscard]] constexpr auto wire_fields(std::type_identity<series_by_body>) {
    using ores::utility::codec::field;
    return ores::utility::codec::field_list{field{"ids", &series_by_body::ids}};
}

[[nodiscard]] constexpr auto wire_fields(std::type_identity<key_point_body>) {
    using ores::utility::codec::field;
    return ores::utility::codec::field_list{
        field{"series_identity", &key_point_body::series_identity},
        field{"coordinates", &key_point_body::coordinates},
        field{"value", &key_point_body::value},
        field{"change_reason_code", &key_point_body::change_reason_code},
        field{"change_commentary", &key_point_body::change_commentary}};
}

[[nodiscard]] constexpr auto wire_fields(std::type_identity<clear_point_body>) {
    using ores::utility::codec::field;
    return ores::utility::codec::field_list{
        field{"series_identity", &clear_point_body::series_identity},
        field{"coordinates", &clear_point_body::coordinates}};
}

[[nodiscard]] constexpr auto wire_fields(std::type_identity<snapshot_body>) {
    using ores::utility::codec::field;
    return ores::utility::codec::field_list{
        field{"series_identity", &snapshot_body::series_identity},
        field{"include_provenance", &snapshot_body::include_provenance}};
}

[[nodiscard]] constexpr auto wire_fields(std::type_identity<slice_body>) {
    using ores::utility::codec::field;
    return ores::utility::codec::field_list{field{"series_identity", &slice_body::series_identity},
                                            field{"component_field", &slice_body::component_field},
                                            field{"component_value", &slice_body::component_value},
                                            field{"from_instant", &slice_body::from_instant},
                                            field{"to_instant", &slice_body::to_instant}};
}

[[nodiscard]] constexpr auto wire_fields(std::type_identity<evolution_body>) {
    using ores::utility::codec::field;
    return ores::utility::codec::field_list{
        field{"series_identity", &evolution_body::series_identity},
        field{"from_instant", &evolution_body::from_instant},
        field{"to_instant", &evolution_body::to_instant},
        field{"instants", &evolution_body::instants}};
}

[[nodiscard]] constexpr auto wire_fields(std::type_identity<compute_body>) {
    using ores::utility::codec::field;
    return ores::utility::codec::field_list{
        field{"bootstrap_config_id", &compute_body::bootstrap_config_id},
        field{"as_of", &compute_body::as_of}};
}

[[nodiscard]] constexpr auto wire_fields(std::type_identity<published_list_body>) {
    using ores::utility::codec::field;
    return ores::utility::codec::field_list{
        field{"party_id", &published_list_body::party_id},
        field{"search", &published_list_body::search},
        field{"include_candidates", &published_list_body::include_candidates},
        field{"include_ended", &published_list_body::include_ended},
        field{"request_id_one_of", &published_list_body::request_id_one_of},
        field{"publish_id_one_of", &published_list_body::publish_id_one_of},
        field{"published_from", &published_list_body::published_from},
        field{"published_to", &published_list_body::published_to},
        field{"publication_id", &published_list_body::publication_id},
        field{"offset", &published_list_body::offset},
        field{"limit", &published_list_body::limit}};
}

[[nodiscard]] constexpr auto wire_fields(std::type_identity<published_sets_body>) {
    using ores::utility::codec::field;
    return ores::utility::codec::field_list{
        field{"series_id", &published_sets_body::series_id},
        field{"limit", &published_sets_body::limit},
        field{"include_candidates", &published_sets_body::include_candidates}};
}

[[nodiscard]] constexpr auto wire_fields(std::type_identity<ladder_body>) {
    using ores::utility::codec::field;
    return ores::utility::codec::field_list{field{"pair_code", &ladder_body::pair_code},
                                            field{"as_of", &ladder_body::as_of}};
}

[[nodiscard]] constexpr auto wire_fields(std::type_identity<families_body>) {
    using ores::utility::codec::field;
    return ores::utility::codec::field_list{field{"currency_code", &families_body::currency_code},
                                            field{"party_id", &families_body::party_id}};
}

[[nodiscard]] constexpr auto wire_fields(std::type_identity<check_member_body>) {
    using ores::utility::codec::field;
    return ores::utility::codec::field_list{
        field{"party_id", &check_member_body::party_id},
        field{"anchor_config_id", &check_member_body::anchor_config_id},
        field{"source_config_id", &check_member_body::source_config_id}};
}

[[nodiscard]] constexpr auto wire_fields(std::type_identity<add_member_body>) {
    using ores::utility::codec::field;
    return ores::utility::codec::field_list{
        field{"party_id", &add_member_body::party_id},
        field{"anchor_config_id", &add_member_body::anchor_config_id},
        field{"source_config_id", &add_member_body::source_config_id},
        field{"name", &add_member_body::name},
        field{"intent", &add_member_body::intent}};
}

[[nodiscard]] constexpr auto wire_fields(std::type_identity<remove_member_body>) {
    using ores::utility::codec::field;
    return ores::utility::codec::field_list{field{"config_id", &remove_member_body::config_id},
                                            field{"intent", &remove_member_body::intent}};
}

[[nodiscard]] constexpr auto wire_fields(std::type_identity<withdraw_body>) {
    using ores::utility::codec::field;
    return ores::utility::codec::field_list{
        field{"publish_id", &withdraw_body::publish_id},
        field{"reason_code", &withdraw_body::reason_code},
        field{"comment", &withdraw_body::comment},
        field{"approval_request_id", &withdraw_body::approval_request_id}};
}

}

namespace curves {

/// A text the screen names in one word: 1 to 100 characters once trimmed.
std::string word_of(const std::string& raw) {
    const auto text = rr::trimmed(raw);
    if (text.empty() || rr::characters_of(text) > 100)
        rr::invalid(std::string(malformed));
    return text;
}

/// An identifier the screen states, refused unless it is one.
std::string uuid_of(const std::string& raw) {
    const auto text = rr::trimmed(raw);
    if (!rr::is_uuid(text))
        rr::invalid(std::string(malformed));
    return text;
}

/// An identifier the screen states or leaves empty, as a party or a request is.
std::string optional_uuid_of(const std::string& raw) {
    const auto text = rr::trimmed(raw);
    if (text.empty())
        return text;
    if (!rr::is_uuid(text))
        rr::invalid(std::string(malformed));
    return text;
}

/// The currency a family is built in, as its three capital letters.
std::string currency_of(const std::string& raw) {
    const auto capital = [](char c) {
        return c >= 'A' && c <= 'Z';
    };
    if (raw.size() != 3 || !std::ranges::all_of(raw, capital))
        rr::invalid(std::string(malformed));
    return raw;
}

/// A new member's name: 1 to 100 capital letters, digits and hyphens.
std::string member_name_of(const std::string& raw) {
    const auto allowed = [](char c) {
        return (c >= 'A' && c <= 'Z') || (c >= '0' && c <= '9') || c == '-';
    };
    if (raw.empty() || raw.size() > 100 || !std::ranges::all_of(raw, allowed))
        rr::invalid(std::string(malformed));
    return raw;
}

/// Why the person makes the change, or the refusal of one that gives no reason.
ores::utility::domain::change_intent reason_of(const rr::stated_intent& stated) {
    auto intent = rr::intent_of(stated);
    if (!intent)
        rr::invalid(std::string(malformed));
    return std::move(*intent);
}

/// An instant as the wire states it.
std::chrono::system_clock::time_point instant_of(const std::string& raw) {
    try {
        return ores::utility::codec::text_form<std::chrono::system_clock::time_point>::from_text(
            rr::trimmed(raw));
    } catch (const std::exception&) {
        rr::invalid(std::string(bad_instant));
    }
}

/// The typed identity as the service reads it.
marketdata_messaging::resolve_series_identity_request identity_of(const curve_identity& in) {
    marketdata_messaging::resolve_series_identity_request out;
    out.asset = word_of(in.asset);
    out.scope = word_of(in.scope);
    out.instrument_type = word_of(in.instrument_type);
    out.quote_type = word_of(in.quote_type);
    out.party_id = optional_uuid_of(in.party_id);
    const auto provider = rr::trimmed(in.provider_code);
    if (rr::characters_of(provider) > 100)
        rr::invalid(std::string(malformed));
    out.provider_code = provider;
    if (in.fields.size() > most_fields)
        rr::invalid(std::string(malformed));
    for (const auto& field : in.fields) {
        marketdata_messaging::series_identity_field named;
        named.name = word_of(field.name);
        named.text = word_of(field.text);
        out.fields.push_back(std::move(named));
    }
    return out;
}

/// The node the screen names: one coordinate for each declared axis.
std::vector<std::string> coordinates_of(const std::vector<std::string>& in) {
    if (in.empty() || in.size() > most_coordinates)
        rr::invalid(std::string(malformed));
    std::vector<std::string> out;
    out.reserve(in.size());
    for (const auto& coordinate : in)
        out.push_back(word_of(coordinate));
    return out;
}

/// The answer an operation's reply states: its payload alone, or the server's
/// refusal at the status the BFF answered it with.
template <typename Reply>
http_response payload_of(const Reply& reply) {
    if (!reply.success)
        rr::refuse(http_status::unprocessable_content, "invalid-request", reply.message);
    return http_response::json(
        rr::object_without_members(json::write(reply), {"success", "message"}));
}

/// The series a screen asks for: the ids it states, or the party's whole
/// catalogue when it states none.
std::vector<marketdata_domain::market_series> series_rows_of(
    const http_request& req, nats_client& session, const std::vector<std::string>& stated) {
    if (stated.size() > series_page)
        rr::invalid(std::string(malformed));
    std::vector<boost::uuids::uuid> ids;
    for (const auto& id : stated)
        ids.push_back(boost::uuids::string_generator()(uuid_of(id)));
    const bool named = !ids.empty();

    std::vector<marketdata_domain::market_series> all;
    for (std::uint32_t page = 0; page < series_pages; ++page) {
        marketdata_messaging::list_market_series_request msg;
        msg.offset = page * series_page;
        msg.limit = series_page;
        if (named) {
            msg.filter.emplace();
            msg.filter->id_one_of = ids;
        }
        const auto reply = forwarding::forward(req, session, msg);
        rr::require_ok(reply.result);
        all.insert(all.end(), reply.market_series.begin(), reply.market_series.end());
        if (named || reply.market_series.size() < series_page)
            break;
    }
    return all;
}

}

}

void curve_routes::register_routes(std::shared_ptr<ores::http::net::router> router,
                                   std::shared_ptr<ores::http::openapi::endpoint_registry> registry,
                                   nats_client& session) {
    using namespace curves;
    using forwarding::guarded;
    const auto add = [&](ores::http::net::route_builder builder) {
        const auto built = builder.tags({"market-data"}).auth_required().build();
        router->add_route(built);
        registry->register_route(built);
    };

    add(router->post("/api/curves/series")
            .catalogue("web_post_curves_series", "market-data", "series", true)
            .body<identity_body>()
            .summary("The series a typed identity names")
            .description("The caller states the identity as typed fields and the service resolves "
                         "it, so no caller builds an oresmd URI and no caller matches on one.")
            .handler([&session](const http_request& req) -> boost::asio::awaitable<http_response> {
                co_return guarded<marketdata_messaging::resolve_series_identity_request>([&] {
                    const auto body = rr::body_of<identity_body>(
                        req, {"series_identity"}, std::string(malformed));
                    marketdata_messaging::resolve_series_identity_request msg =
                        identity_of(body.series_identity);
                    return payload_of(forwarding::forward(req, session, msg));
                });
            }));

    add(router->post("/api/curves/series-by-id")
            .catalogue("web_post_curves_series_by_id", "market-data", "series_by_id", true)
            .body<series_by_body>()
            .summary("The oresmd URI of each series a set of ids names")
            .description("A blueprint holds its output series as a soft reference, so the screen "
                         "that lists blueprints names each one and reads its URI here. No id "
                         "asks for every series the caller's party holds.")
            .handler([&session](const http_request& req) -> boost::asio::awaitable<http_response> {
                co_return guarded<marketdata_messaging::list_market_series_request>([&] {
                    const auto body =
                        rr::lenient_body_of<series_by_body>(req, {"ids"}, std::string(malformed));
                    std::vector<std::string> written;
                    for (const auto& series : series_rows_of(req, session, body.ids))
                        written.push_back("{\"id\":" + json::write(rr::as_text(series.id)) +
                                          ",\"uri\":" + json::write(series.oresmd_uri) + "}");
                    return http_response::json("{\"series\":" + rr::array_of(written) + "}");
                });
            }));

    add(router->post("/api/curves/compute")
            .catalogue("web_post_curves_compute", "market-data", "compute", true)
            .body<compute_body>()
            .summary("Build a recipe's curve at an instant and echo its points")
            .description("Nothing is written and nothing is published; the check tab reads the "
                         "answer, so a refusal is the recipe's or the market's.")
            .handler([&session](const http_request& req) -> boost::asio::awaitable<http_response> {
                co_return guarded<marketdata_messaging::compute_curve_request>([&] {
                    const auto body = rr::body_of<compute_body>(
                        req, {"bootstrap_config_id", "as_of"}, std::string(malformed));
                    marketdata_messaging::compute_curve_request msg;
                    msg.bootstrap_config_id = uuid_of(body.bootstrap_config_id);
                    msg.as_of = instant_of(body.as_of);
                    return payload_of(forwarding::forward(req, session, msg));
                });
            }));

    add(router->post("/api/curves/series-list")
            .catalogue("web_post_curves_series_list", "market-data", "series_list", true)
            .body<series_list_body>()
            .summary("The series the caller's party can see, each as its identity")
            .description("The body may be empty, which asks across the parties the caller's "
                         "session sees.")
            .handler([&session](const http_request& req) -> boost::asio::awaitable<http_response> {
                co_return guarded<marketdata_messaging::list_series_identities_request>([&] {
                    const auto body = rr::lenient_body_of<series_list_body>(
                        req, {"party_id"}, std::string(malformed));
                    marketdata_messaging::list_series_identities_request msg;
                    msg.party_id = optional_uuid_of(body.party_id);
                    return payload_of(forwarding::forward(req, session, msg));
                });
            }));

    add(router->post("/api/curves/manual-point")
            .catalogue("web_post_curves_manual_point", "market-data", "manual_point", true)
            .body<key_point_body>()
            .summary("Key a manual point on one node")
            .description("The point holds the node until it is cleared, and the feed value shows "
                         "again only then.")
            .handler([&session](const http_request& req) -> boost::asio::awaitable<http_response> {
                co_return guarded<marketdata_messaging::key_manual_point_request>([&] {
                    const auto body = rr::body_of<key_point_body>(req,
                                                                  {"series_identity",
                                                                   "coordinates",
                                                                   "value",
                                                                   "change_reason_code",
                                                                   "change_commentary"},
                                                                  std::string(malformed));
                    marketdata_messaging::key_manual_point_request msg;
                    msg.series_identity = identity_of(body.series_identity);
                    msg.coordinates = coordinates_of(body.coordinates);
                    const auto value = rr::trimmed(body.value);
                    if (value.empty() || rr::characters_of(value) > 40)
                        rr::invalid(std::string(malformed));
                    msg.value = value;
                    msg.change_reason_code = word_of(body.change_reason_code);
                    const auto note = rr::trimmed(body.change_commentary);
                    if (note.empty() || rr::characters_of(note) > 2000)
                        rr::invalid(std::string(malformed));
                    msg.change_commentary = note;
                    return payload_of(forwarding::forward(req, session, msg));
                });
            }));

    add(router->post("/api/curves/manual-point/clear")
            .catalogue("web_post_curves_manual_point_clear", "market-data", "clear", true)
            .body<clear_point_body>()
            .summary("Clear the manual point on one node")
            .description("The feed value shows again once the manual point is cleared.")
            .handler([&session](const http_request& req) -> boost::asio::awaitable<http_response> {
                co_return guarded<marketdata_messaging::clear_manual_point_request>([&] {
                    const auto body = rr::body_of<clear_point_body>(
                        req, {"series_identity", "coordinates"}, std::string(malformed));
                    marketdata_messaging::clear_manual_point_request msg;
                    msg.series_identity = identity_of(body.series_identity);
                    msg.coordinates = coordinates_of(body.coordinates);
                    return payload_of(forwarding::forward(req, session, msg));
                });
            }));

    add(router->post("/api/curves/snapshot")
            .catalogue("web_post_curves_snapshot", "market-data", "snapshot", true)
            .body<snapshot_body>()
            .summary("The object at one instant, with the age of its oldest point")
            .description("The instant the answer is as of travels with it, so a reader measures "
                         "an age from the market and not from its own clock.")
            .handler([&session](const http_request& req) -> boost::asio::awaitable<http_response> {
                co_return guarded<marketdata_messaging::get_curve_snapshot_request>([&] {
                    const auto body = rr::lenient_body_of<snapshot_body>(
                        req, {"series_identity", "include_provenance"}, std::string(malformed));
                    marketdata_messaging::get_curve_snapshot_request msg;
                    msg.series_identity = identity_of(body.series_identity);
                    msg.include_provenance = body.include_provenance;
                    return payload_of(forwarding::forward(req, session, msg));
                });
            }));

    add(router->post("/api/curves/slice")
            .catalogue("web_post_curves_slice", "market-data", "slice", true)
            .body<slice_body>()
            .summary("One slice of the object over a range, at one component")
            .description("The component fixes one axis and the slice varies over the other, "
                         "oldest instant first.")
            .handler([&session](const http_request& req) -> boost::asio::awaitable<http_response> {
                co_return guarded<marketdata_messaging::get_series_slice_request>([&] {
                    const auto body = rr::body_of<slice_body>(req,
                                                              {"series_identity",
                                                               "component_field",
                                                               "component_value",
                                                               "from_instant",
                                                               "to_instant"},
                                                              std::string(malformed));
                    marketdata_messaging::get_series_slice_request msg;
                    msg.series_identity = identity_of(body.series_identity);
                    msg.component_field = word_of(body.component_field);
                    msg.component_value = word_of(body.component_value);
                    msg.from_instant = instant_of(body.from_instant);
                    msg.to_instant = instant_of(body.to_instant);
                    if (msg.to_instant < msg.from_instant)
                        rr::invalid(std::string(backwards));
                    return payload_of(forwarding::forward(req, session, msg));
                });
            }));

    add(router->post("/api/curves/evolution")
            .catalogue("web_post_curves_evolution", "market-data", "evolution", true)
            .body<evolution_body>()
            .summary("The object's evolution over a range, or at the instants stated")
            .description("A stated set of instants replaces the range, which is why the range is "
                         "not sent with it.")
            .handler([&session](const http_request& req) -> boost::asio::awaitable<http_response> {
                co_return guarded<marketdata_messaging::get_series_evolution_request>([&] {
                    const auto body = rr::lenient_body_of<evolution_body>(
                        req,
                        {"series_identity", "from_instant", "to_instant", "instants"},
                        std::string(malformed));
                    if (body.instants.size() > most_instants)
                        rr::invalid(std::string(malformed));
                    marketdata_messaging::get_series_evolution_request msg;
                    msg.series_identity = identity_of(body.series_identity);
                    if (body.instants.empty()) {
                        if (!body.from_instant || !body.to_instant)
                            rr::invalid(std::string(no_range));
                        msg.from_instant = instant_of(*body.from_instant);
                        msg.to_instant = instant_of(*body.to_instant);
                        if (msg.to_instant < msg.from_instant)
                            rr::invalid(std::string(backwards));
                    } else {
                        msg.from_instant = no_instant;
                        msg.to_instant = no_instant;
                        for (const auto& instant : body.instants)
                            msg.instants.push_back(instant_of(instant));
                    }
                    return payload_of(forwarding::forward(req, session, msg));
                });
            }));

    add(router->post("/api/curves/published")
            .catalogue("web_post_curves_published", "market-data", "published", true)
            .body<published_list_body>()
            .summary("The tenant's published sets, with the state each is in")
            .description("The read is the list screen's whole page: the filters and the pager are "
                         "the service's, so a screen never filters a page it was given.")
            .handler([&session](const http_request& req) -> boost::asio::awaitable<http_response> {
                co_return guarded<marketdata_messaging::list_published_curves_request>([&] {
                    const auto body =
                        rr::lenient_body_of<published_list_body>(req,
                                                                 {"party_id",
                                                                  "search",
                                                                  "include_candidates",
                                                                  "include_ended",
                                                                  "request_id_one_of",
                                                                  "publish_id_one_of",
                                                                  "published_from",
                                                                  "published_to",
                                                                  "publication_id",
                                                                  "offset",
                                                                  "limit"},
                                                                 std::string(malformed));
                    marketdata_messaging::list_published_curves_request msg;
                    msg.party_id = optional_uuid_of(body.party_id);
                    const auto search = rr::trimmed(body.search);
                    if (rr::characters_of(search) > 200)
                        rr::invalid(std::string(malformed));
                    msg.search = search;
                    msg.include_candidates = body.include_candidates;
                    msg.include_ended = body.include_ended;
                    if (body.request_id_one_of.size() > 100)
                        rr::invalid(std::string(malformed));
                    for (const auto& id : body.request_id_one_of)
                        msg.request_id_one_of.push_back(uuid_of(id));
                    if (body.publish_id_one_of.size() > most_set_ids)
                        rr::invalid(std::string(malformed));
                    for (const auto& id : body.publish_id_one_of)
                        msg.publish_id_one_of.push_back(uuid_of(id));
                    // The window a publication run published in, half-open so two
                    // runs stated by their own minutes never share a set.
                    if (body.published_from)
                        msg.published_from = instant_of(*body.published_from);
                    if (body.published_to)
                        msg.published_to = instant_of(*body.published_to);
                    if (msg.published_from && msg.published_to &&
                        *msg.published_to < *msg.published_from)
                        rr::invalid(std::string(window_backwards));
                    // The act whose sets are wanted: one row, so its sets are a
                    // join and not a window of instants.
                    if (!body.publication_id.empty())
                        msg.publication_id = uuid_of(body.publication_id);
                    if (body.offset < 0 || body.limit < 1 || body.limit > 200)
                        rr::invalid(std::string(malformed));
                    msg.offset = static_cast<std::uint32_t>(body.offset);
                    msg.limit = static_cast<std::uint32_t>(body.limit);
                    return payload_of(forwarding::forward(req, session, msg));
                });
            }));

    add(router->post("/api/curves/published-sets")
            .catalogue("web_post_curves_published_sets", "market-data", "published_sets", true)
            .body<published_sets_body>()
            .summary("One curve's last published sets, with the pillars each holds")
            .description("The sets are read beside their points because the snapshot read serves "
                         "the market at the caller's clock, and a set built at an earlier as-of is "
                         "not that.")
            .handler([&session](const http_request& req) -> boost::asio::awaitable<http_response> {
                co_return guarded<marketdata_messaging::get_published_curve_sets_request>([&] {
                    const auto body = rr::lenient_body_of<published_sets_body>(
                        req, {"series_id", "limit", "include_candidates"}, std::string(malformed));
                    marketdata_messaging::get_published_curve_sets_request msg;
                    msg.series_id = uuid_of(body.series_id);
                    if (body.limit < 1 || body.limit > 20)
                        rr::invalid(std::string(malformed));
                    msg.limit = static_cast<std::uint32_t>(body.limit);
                    msg.include_candidates = body.include_candidates;
                    return payload_of(forwarding::forward(req, session, msg));
                });
            }));

    add(router->post("/api/curves/fx-forward-ladder")
            .catalogue(
                "web_post_curves_fx_forward_ladder", "market-data", "fx_forward_ladder", true)
            .body<ladder_body>()
            .summary("The caller party's published forward set of one pair, with where each "
                     "number came from")
            .description("The party is the session's, so the body names none.")
            .handler([&session](const http_request& req) -> boost::asio::awaitable<http_response> {
                co_return guarded<marketdata_messaging::get_published_fx_forward_request>([&] {
                    const auto body = rr::body_of<ladder_body>(
                        req, {"pair_code", "as_of"}, std::string(malformed));
                    marketdata_messaging::get_published_fx_forward_request msg;
                    msg.pair_code = word_of(body.pair_code);
                    msg.as_of = instant_of(body.as_of);
                    return payload_of(forwarding::forward(req, session, msg));
                });
            }));

    add(router->post("/api/curves/published/withdraw")
            .catalogue("web_post_curves_published_withdraw", "market-data", "withdraw", true)
            .body<withdraw_body>()
            .summary("Take a published set out of use")
            .description("The reason is a change reason code the service validates, and the "
                         "request is the one that authorised the act when a decision stands "
                         "behind it.")
            .handler([&session](const http_request& req) -> boost::asio::awaitable<http_response> {
                co_return guarded<marketdata_messaging::withdraw_curve_request>([&] {
                    const auto body = rr::lenient_body_of<withdraw_body>(
                        req,
                        {"publish_id", "reason_code", "comment", "approval_request_id"},
                        std::string(malformed));
                    marketdata_messaging::withdraw_curve_request msg;
                    msg.publish_id = uuid_of(body.publish_id);
                    msg.reason_code = word_of(body.reason_code);
                    const auto comment = rr::trimmed(body.comment);
                    if (rr::characters_of(comment) > 500)
                        rr::invalid(std::string(malformed));
                    msg.comment = comment;
                    msg.approval_request_id = optional_uuid_of(body.approval_request_id);
                    return payload_of(forwarding::forward(req, session, msg));
                });
            }));

    add(router->post("/api/curves/families")
            .catalogue("web_post_curves_families", "market-data", "families", true)
            .body<families_body>(nullptr, false)
            .summary("The curve families one party holds in one currency")
            .description("The members come in the order the build plans them, each with what its "
                         "last build and publish left. No currency asks for the currencies "
                         "alone, and no party for the session's own.")
            .handler([&session](const http_request& req) -> boost::asio::awaitable<http_response> {
                co_return guarded<marketdata_messaging::get_currency_curve_families_request>([&] {
                    const auto body =
                        req.body.empty() ?
                            families_body{} :
                            rr::lenient_body_of<families_body>(
                                req, {"currency_code", "party_id"}, std::string(malformed));
                    marketdata_messaging::get_currency_curve_families_request msg;
                    if (!body.currency_code.empty())
                        msg.currency_code = currency_of(body.currency_code);
                    msg.party_id = optional_uuid_of(body.party_id);
                    return payload_of(forwarding::forward(req, session, msg));
                });
            }));

    add(router->post("/api/curves/families/build")
            .catalogue("web_post_curves_families_build", "market-data", "family_build", true)
            .body<families_body>()
            .summary("Build a currency's members and store each solved one as a candidate")
            .description("Nothing is published, and each member says how its build ended.")
            .handler([&session](const http_request& req) -> boost::asio::awaitable<http_response> {
                co_return guarded<marketdata_messaging::build_curve_family_request>([&] {
                    const auto body = rr::lenient_body_of<families_body>(
                        req, {"currency_code", "party_id"}, std::string(malformed));
                    marketdata_messaging::build_curve_family_request msg;
                    msg.currency_code = currency_of(body.currency_code);
                    msg.party_id = optional_uuid_of(body.party_id);
                    return payload_of(forwarding::forward(req, session, msg));
                });
            }));

    add(router->post("/api/curves/families/check-member")
            .catalogue(
                "web_post_curves_families_check_member", "market-data", "family_check_member", true)
            .body<check_member_body>()
            .summary("Whether a projection solves as a member of a family")
            .description("The member is built in memory and nothing is written.")
            .handler([&session](const http_request& req) -> boost::asio::awaitable<http_response> {
                co_return guarded<marketdata_messaging::check_curve_family_member_request>([&] {
                    const auto body = rr::lenient_body_of<check_member_body>(
                        req,
                        {"party_id", "anchor_config_id", "source_config_id"},
                        std::string(malformed));
                    marketdata_messaging::check_curve_family_member_request msg;
                    msg.party_id = optional_uuid_of(body.party_id);
                    msg.anchor_config_id = uuid_of(body.anchor_config_id);
                    msg.source_config_id = uuid_of(body.source_config_id);
                    return payload_of(forwarding::forward(req, session, msg));
                });
            }));

    add(router->post("/api/curves/families/add-member")
            .catalogue(
                "web_post_curves_families_add_member", "market-data", "family_add_member", true)
            .body<add_member_body>()
            .summary("Start the run that adds a projection member to a family")
            .description("The answer names the run, and the member exists once the run completes.")
            .handler([&session](const http_request& req) -> boost::asio::awaitable<http_response> {
                co_return guarded<marketdata_messaging::add_curve_family_member_request>([&] {
                    const auto body = rr::lenient_body_of<add_member_body>(
                        req,
                        {"party_id", "anchor_config_id", "source_config_id", "name", "intent"},
                        std::string(malformed));
                    marketdata_messaging::add_curve_family_member_request msg;
                    msg.party_id = optional_uuid_of(body.party_id);
                    msg.anchor_config_id = uuid_of(body.anchor_config_id);
                    msg.source_config_id = uuid_of(body.source_config_id);
                    msg.name = member_name_of(body.name);
                    auto intent = reason_of(body.intent);
                    msg.change_reason_code = std::move(intent.reason_code);
                    msg.change_commentary = std::move(intent.commentary);
                    return payload_of(forwarding::forward(req, session, msg));
                });
            }));

    add(router->post("/api/curves/families/remove-member")
            .catalogue("web_post_curves_families_remove_member",
                       "market-data",
                       "family_remove_member",
                       true)
            .body<remove_member_body>()
            .summary("Retire one member's blueprint")
            .description("A blueprint a member discounts off is refused with that member's name. "
                         "The store refuses it too, for the removal that races a new member.")
            .handler([&session](const http_request& req) -> boost::asio::awaitable<http_response> {
                co_return guarded<refdata_messaging::delete_ir_curve_bootstrap_config_request>([&] {
                    const auto body = rr::lenient_body_of<remove_member_body>(
                        req, {"config_id", "intent"}, std::string(malformed));
                    const auto stated = uuid_of(body.config_id);
                    refdata_messaging::delete_ir_curve_bootstrap_config_request msg;
                    msg.removal.key.id = boost::uuids::string_generator()(stated);
                    msg.removal.precondition.kind = ores::utility::domain::precondition_kind::any;
                    msg.removal.precondition.version = std::nullopt;
                    msg.intent = reason_of(body.intent);

                    const auto blueprints = forwarding::forward_all(
                        req,
                        session,
                        refdata_messaging::list_ir_curve_bootstrap_configs_request{},
                        &refdata_messaging::list_ir_curve_bootstrap_configs_response::
                            bootstrap_configs);
                    if (const auto refused =
                            curve_blueprint_removal_refusal(blueprints, msg.removal.key.id))
                        rr::refuse(http_status::conflict, "conflict", *refused);

                    rr::require_done(forwarding::forward(req, session, msg).result);
                    return http_response::json("{\"removed\":" + json::write(stated) + "}");
                });
            }));
}

}
