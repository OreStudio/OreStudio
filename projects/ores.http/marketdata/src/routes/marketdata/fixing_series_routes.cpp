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
#include "ores.http/routes/marketdata/fixing_series_routes.hpp"
#include "ores.http.api/domain/http_request.hpp"
#include "ores.http.api/domain/http_response.hpp"
#include "ores.http.api/net/record_routes.hpp"
#include "ores.http.api/net/view_answer.hpp"
#include "ores.http.nats/forwarding.hpp"
#include "ores.logging/logger.hpp"
#include "ores.marketdata.api/messaging/feed_protocol.hpp"
#include "ores.marketdata.api/messaging/feed_scope_protocol.hpp"
#include "ores.marketdata.api/messaging/fixing_read_operations_protocol.hpp"
#include "ores.marketdata.api/messaging/market_fixing_protocol.hpp"
#include "ores.marketdata.api/messaging/market_series_protocol.hpp"
#include "ores.marketdata.api/messaging/operations_protocol.hpp"
#include "ores.marketdata.api/messaging/produced_object_operation_protocol.hpp"
#include "ores.marketdata.api/messaging/provider_protocol.hpp"
#include "ores.marketdata.api/messaging/session_protocol.hpp"
#include "ores.marketdata.api/messaging/supplier_protocol.hpp"
#include "ores.platform/time/datetime.hpp"
#include "ores.utility/codec/json_codec.hpp"
#include "ores.utility/codec/text_form.hpp"
#include <boost/asio/awaitable.hpp>
#include <boost/uuid/uuid_io.hpp>
#include <algorithm>
#include <chrono>
#include <map>
#include <optional>
#include <set>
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

using ores::http::domain::http_request;
using ores::http::domain::http_response;
using ores::http::domain::http_status;
using ores::nats::service::nats_client;

/// The sentence the read states when its address names no item.
constexpr std::string_view fixing_series_refused = "An item's fixings are named by its URI.";

/// How long an item's series stays fresh: its fixings arrive daily, not by the second.
constexpr std::chrono::seconds fixing_series_stale_after{5 * 60};

auto& fixing_series_lg() {
    static auto instance = ores::logging::make_logger("ores.http.marketdata.fixing_series_routes");
    return instance;
}

/// One fixing as the screen reads it: its date, its value and the source that stated it.
std::string fixing_json(const marketdata_domain::market_fixing& fixing) {
    return "{\"date\":" +
           json::write(ores::platform::time::datetime::to_iso8601_date(fixing.fixing_date)) +
           ",\"value\":" + json::write(fixing.value) + ",\"source\":" + json::write(fixing.source) +
           "}";
}

/// The stating unit's own bodies and helpers, named apart from the other units
/// that build into one translation unit with it.
namespace stating {

/// The sentence the writes state when the body is not one they act on.
constexpr std::string_view stated_fixing_malformed =
    "A stated fixing is named by its item, its day, its value, the reason and the commentary.";

/// A code the screen states: 1 to 100 characters once trimmed.
std::string word_of(const std::string& raw) {
    const auto text = rr::trimmed(raw);
    if (text.empty() || rr::characters_of(text) > 100)
        rr::invalid(std::string(stated_fixing_malformed));
    return text;
}

/// The explanation the screen states: 1 to 2000 characters once trimmed.
std::string note_of(const std::string& raw) {
    const auto text = rr::trimmed(raw);
    if (text.empty() || rr::characters_of(text) > 2000)
        rr::invalid(std::string(stated_fixing_malformed));
    return text;
}

/// The day the screen states, as the wire writes a date.
std::chrono::year_month_day day_of(const std::string& raw) {
    std::chrono::year_month_day day;
    try {
        day = ores::utility::codec::text_form<std::chrono::year_month_day>::from_text(
            rr::trimmed(raw));
    } catch (const std::exception&) {
        rr::invalid(std::string(stated_fixing_malformed));
    }
    if (!day.ok())
        rr::invalid(std::string(stated_fixing_malformed));
    return day;
}

/// The answer a stated fixing writes: the day, and what the write did to it.
http_response stated_answer(const std::string& day, std::string_view done) {
    return http_response::json("{\"day\":" + json::write(day) +
                               ",\"done\":" + json::write(std::string(done)) + "}");
}

/// The body that states one day of a fixing item.
struct state_fixing_body {
    std::string item;
    std::string provider_code;
    std::string fixing_date;
    std::string value;
    std::string change_reason_code;
    std::string change_commentary;
};

/// The body that releases a stated day, naming it as the statement named it.
struct clear_stated_fixing_body {
    std::string item;
    std::string provider_code;
    std::string fixing_date;
};

[[nodiscard]] constexpr auto wire_fields(std::type_identity<state_fixing_body>) {
    using ores::utility::codec::field;
    return ores::utility::codec::field_list{
        field{"item", &state_fixing_body::item},
        field{"provider_code", &state_fixing_body::provider_code},
        field{"fixing_date", &state_fixing_body::fixing_date},
        field{"value", &state_fixing_body::value},
        field{"change_reason_code", &state_fixing_body::change_reason_code},
        field{"change_commentary", &state_fixing_body::change_commentary}};
}

[[nodiscard]] constexpr auto wire_fields(std::type_identity<clear_stated_fixing_body>) {
    using ores::utility::codec::field;
    return ores::utility::codec::field_list{
        field{"item", &clear_stated_fixing_body::item},
        field{"provider_code", &clear_stated_fixing_body::provider_code},
        field{"fixing_date", &clear_stated_fixing_body::fixing_date}};
}

}

}

http_response fixing_series_routes::fixing_series_answer(const http_request& req,
                                                         std::string body) {
    return ores::http::net::view_answer(
        req,
        std::move(body),
        ores::http::net::view_cache_policy::fresh_for(fixing_series_stale_after));
}

void fixing_series_routes::register_routes(
    std::shared_ptr<ores::http::net::router> router,
    std::shared_ptr<ores::http::openapi::endpoint_registry> registry,
    nats_client& session) {
    using forwarding::guarded;
    using namespace stating;
    const auto built =
        router->get("/api/marketdata/fixing-series")
            .catalogue("web_get_marketdata_fixing_series", "market-data", "fixing_series", false)
            .summary("One item's fixing series, with the publisher and feeds behind it")
            .description("A composed view owned by ores.marketdata: the series the oresmd URI "
                         "names, its fixings oldest first, the publisher that fills it, and the "
                         "feeds that carry it with the supplier behind each session. A URI the "
                         "store holds no series for answers a null series rather than an empty "
                         "one, so a screen says the item is unknown instead of the item being "
                         "quiet. The answer carries an ETag and stays fresh for 5 minutes.")
            .tags({"marketdata"})
            .auth_required()
            .query_param("uri", "string", "", true, "The item, as an oresmd URI")
            .query_param("provider",
                         "string",
                         "",
                         false,
                         "The provider that publishes the series, where several do")
            .handler([&session](const http_request& req) -> boost::asio::awaitable<http_response> {
                co_return guarded<marketdata_messaging::list_market_series_request>([&] {
                    rr::refuse_unknown_params(req, {"uri", "provider"});
                    const auto uri = req.get_query_param("uri");
                    if (uri.empty())
                        rr::invalid(std::string(fixing_series_refused));
                    const auto provider = rr::trimmed(req.get_query_param("provider"));
                    if (rr::characters_of(provider) > 100)
                        rr::invalid("A provider is named by a code of up to 100 characters.");

                    const auto series_rows = forwarding::forward_all(
                        req,
                        session,
                        marketdata_messaging::list_market_series_request{},
                        &marketdata_messaging::list_market_series_response::market_series);
                    // Several providers publish a series of one address. A read that names
                    // none answers the first the store lists.
                    const auto found = std::ranges::find_if(series_rows, [&](const auto& row) {
                        return row.oresmd_uri == uri &&
                               (provider.empty() || row.provider_code == provider);
                    });
                    if (found == series_rows.end())
                        return fixing_series_answer(req, "{\"series\":null}");

                    const auto& series = *found;
                    const auto series_key = boost::uuids::to_string(series.id);

                    marketdata_messaging::list_market_fixings_request fixings_read;
                    fixings_read.filter.emplace();
                    fixings_read.filter->series_id_one_of =
                        std::vector<boost::uuids::uuid>{series.id};
                    auto fixings = forwarding::forward_all(
                        req,
                        session,
                        fixings_read,
                        &marketdata_messaging::list_market_fixings_response::market_fixings);
                    std::ranges::sort(fixings, {}, &marketdata_domain::market_fixing::fixing_date);

                    const auto publishers = forwarding::forward_all(
                        req,
                        session,
                        marketdata_messaging::list_providers_request{},
                        &marketdata_messaging::list_providers_response::providers);
                    const auto feed_rows =
                        forwarding::forward_all(req,
                                                session,
                                                marketdata_messaging::list_feeds_request{},
                                                &marketdata_messaging::list_feeds_response::feeds);
                    const auto scopes = forwarding::forward_all(
                        req,
                        session,
                        marketdata_messaging::list_feed_scopes_request{},
                        &marketdata_messaging::list_feed_scopes_response::scopes);
                    const auto sessions = forwarding::forward_all(
                        req,
                        session,
                        marketdata_messaging::list_sessions_request{},
                        &marketdata_messaging::list_sessions_response::sessions);
                    const auto suppliers = forwarding::forward_all(
                        req,
                        session,
                        marketdata_messaging::list_suppliers_request{},
                        &marketdata_messaging::list_suppliers_response::suppliers);

                    std::set<std::string> carried_by;
                    for (const auto& scope : scopes)
                        if (scope.item == uri)
                            carried_by.insert(boost::uuids::to_string(scope.feed_id));

                    std::map<std::string, const marketdata_domain::session*> session_of;
                    for (const auto& one : sessions)
                        session_of.emplace(one.code, &one);
                    std::map<std::string, const marketdata_domain::supplier*> supplier_of;
                    for (const auto& one : suppliers)
                        supplier_of.emplace(one.code, &one);

                    std::vector<std::string> feed_rows_written;
                    for (const auto& feed : feed_rows) {
                        if (!carried_by.contains(boost::uuids::to_string(feed.id)))
                            continue;
                        std::string environment;
                        std::string supplier_name;
                        const auto session_found = session_of.find(feed.session_code);
                        if (session_found != session_of.end()) {
                            environment = session_found->second->environment;
                            const auto supplier_found =
                                supplier_of.find(session_found->second->supplier_code);
                            if (supplier_found != supplier_of.end())
                                supplier_name = supplier_found->second->name;
                        }
                        feed_rows_written.push_back(
                            "{\"id\":" + json::write(boost::uuids::to_string(feed.id)) +
                            ",\"name\":" + json::write(feed.name) +
                            ",\"service\":" + json::write(feed.service) +
                            ",\"session_code\":" + json::write(feed.session_code) +
                            ",\"environment\":" + json::write(environment) +
                            ",\"supplier_name\":" + json::write(supplier_name) + "}");
                    }

                    std::optional<std::string> publisher_code;
                    std::optional<std::string> publisher_name;
                    const auto publisher = std::ranges::find(
                        publishers, series.provider_code, &marketdata_domain::provider::code);
                    if (publisher != publishers.end()) {
                        publisher_code = publisher->code;
                        publisher_name = publisher->name;
                    }

                    std::vector<std::string> values;
                    values.reserve(fixings.size());
                    for (const auto& fixing : fixings)
                        values.push_back(fixing_json(fixing));
                    const auto first = fixings.empty() ?
                                           std::string{} :
                                           ores::platform::time::datetime::to_iso8601_date(
                                               fixings.front().fixing_date);
                    const auto last = fixings.empty() ?
                                          std::string{} :
                                          ores::platform::time::datetime::to_iso8601_date(
                                              fixings.back().fixing_date);

                    ORES_LOG_SEV(fixing_series_lg(), ores::logging::debug)
                        << "The item's series " << series_key << " holds " << values.size()
                        << " fixings and " << feed_rows_written.size() << " feeds";

                    marketdata_messaging::list_series_sources_request sources_read;
                    sources_read.oresmd_uri = series.oresmd_uri;
                    const auto made_from = forwarding::forward(req, session, sources_read);
                    // The sources are an addition to the page of a series: a read of them
                    // that fails leaves the series readable, and the answer says so.
                    if (!made_from.success)
                        ORES_LOG_SEV(fixing_series_lg(), ores::logging::warn)
                            << "The sources of series " << series_key
                            << " were not read: " << made_from.message;
                    using ores::platform::time::datetime;
                    std::vector<std::string> source_rows;
                    source_rows.reserve(made_from.sources.size());
                    for (const auto& source : made_from.sources)
                        source_rows.push_back(
                            "{\"series_id\":" + json::write(source.series_id) +
                            ",\"oresmd_uri\":" + json::write(source.oresmd_uri) +
                            ",\"provider_code\":" + json::write(source.provider_code) +
                            ",\"derivation_kind\":" + json::write(source.derivation_kind) +
                            ",\"points\":" + std::to_string(source.points) + "}");
                    const auto sources_as_of =
                        made_from.as_of ? json::write(datetime::to_iso8601_utc(*made_from.as_of)) :
                                          std::string("null");

                    std::string publisher_json("null");
                    if (publisher_code)
                        publisher_json = "{\"code\":" + json::write(*publisher_code) +
                                         ",\"name\":" + json::write(*publisher_name) + "}";

                    return fixing_series_answer(
                        req,
                        "{\"series\":{\"id\":" + json::write(series_key) +
                            ",\"oresmd_uri\":" + json::write(series.oresmd_uri) +
                            ",\"provider_code\":" + json::write(series.provider_code) +
                            ",\"version\":" + std::to_string(series.version) +
                            ",\"derivation_kind\":" + json::write(series.derivation_kind) +
                            ",\"derivation_config_version\":" +
                            std::to_string(series.derivation_config_version) + "}" +
                            ",\"publisher\":" + publisher_json + ",\"values\":{\"first\":" +
                            json::write(first) + ",\"last\":" + json::write(last) + ",\"count\":" +
                            std::to_string(values.size()) + ",\"rows\":" + rr::array_of(values) +
                            "}" + ",\"feeds\":" + rr::array_of(feed_rows_written) +
                            ",\"sources\":" + rr::array_of(source_rows) +
                            ",\"sources_as_of\":" + sources_as_of +
                            ",\"sources_read\":" + (made_from.success ? "true" : "false") + "}");
                });
            })
            .build();
    router->add_route(built);
    registry->register_route(built);

    const auto listed =
        router->get("/api/marketdata/fixing-observations")
            .catalogue("web_get_marketdata_fixing_observations",
                       "market-data",
                       "fixing_observations",
                       false)
            .summary("Every FX and IR fixing series the store holds, as a screen lists them")
            .description("A composed view owned by ores.marketdata: one row for each fixing "
                         "series the store holds, with what it fixes, the source its values came "
                         "from, the value of its latest day and how many days it holds. A series "
                         "that holds no value is a row with a count of zero, because a series "
                         "that ended is a fact the screen states. The filters name one asset "
                         "class, one currency and one source; the answer carries an ETag and "
                         "stays fresh for 5 minutes.")
            .tags({"marketdata"})
            .auth_required()
            .query_param("asset_class", "string", "", false, "fx or ir, or empty for both")
            .query_param("currency", "string", "", false, "A currency, or empty for every one")
            .query_param("source", "string", "", false, "A source, or empty for every one")
            .handler([&session](const http_request& req) -> boost::asio::awaitable<http_response> {
                co_return guarded<marketdata_messaging::list_fixing_series_summaries_request>([&] {
                    rr::refuse_unknown_params(req, {"asset_class", "currency", "source"});
                    marketdata_messaging::list_fixing_series_summaries_request summary;
                    summary.asset_class = req.get_query_param("asset_class");
                    summary.currency = req.get_query_param("currency");
                    summary.source = req.get_query_param("source");
                    const auto reply = forwarding::forward(req, session, summary);
                    ores::http::net::record_routes::require_ok(reply.result);
                    const auto& rows = reply.series;
                    std::vector<std::string> written;
                    written.reserve(rows.size());
                    for (const auto& one : rows) {
                        written.push_back(
                            "{\"series_id\":" + json::write(one.series_id) +
                            ",\"oresmd_uri\":" + json::write(one.oresmd_uri) +
                            ",\"asset_class\":" + json::write(one.asset_class) +
                            ",\"index_label\":" + json::write(one.index_label) +
                            ",\"source\":" + json::write(one.source) +
                            ",\"provider_code\":" + json::write(one.provider_code) +
                            ",\"provider_name\":" + json::write(one.provider_name) +
                            ",\"latest_value\":" + json::write(one.latest_value) +
                            ",\"latest_date\":" +
                            (one.latest_date ?
                                 json::write(ores::platform::time::datetime::to_iso8601_date(
                                     *one.latest_date)) :
                                 "null") +
                            ",\"days\":" + std::to_string(one.days) +
                            ",\"derivation_kind\":" + json::write(one.derivation_kind) + "}");
                    }
                    return fixing_series_answer(req, "{\"series\":" + rr::array_of(written) + "}");
                });
            })
            .build();
    router->add_route(listed);
    registry->register_route(listed);

    const auto stated =
        router->post("/api/marketdata/fixings")
            .catalogue("web_post_marketdata_fixings", "market-data", "fixings", true)
            .body<state_fixing_body>()
            .summary("State a fixing day the platform did not")
            .description("A party states the value of one day of a fixing item, with the reason "
                         "for it and an explanation. The day then reads beside the days the "
                         "source published and the days a derivation computed, under a source of "
                         "its own, so no reader mistakes it for one the platform stated. A day "
                         "the series already holds is refused and says which. The answer names "
                         "the day and what the write did to it.")
            .tags({"marketdata"})
            .auth_required()
            .handler([&session](const http_request& req) -> boost::asio::awaitable<http_response> {
                co_return guarded<marketdata_messaging::state_fixing_request>([&] {
                    const auto body =
                        rr::body_of<state_fixing_body>(req,
                                                       {"item",
                                                        "provider_code",
                                                        "fixing_date",
                                                        "value",
                                                        "change_reason_code",
                                                        "change_commentary"},
                                                       std::string(stated_fixing_malformed));
                    marketdata_messaging::state_fixing_request msg;
                    msg.item = word_of(body.item);
                    msg.provider_code = rr::trimmed(body.provider_code);
                    msg.fixing_date = day_of(body.fixing_date);
                    const auto value = rr::trimmed(body.value);
                    if (value.empty() || rr::characters_of(value) > 40)
                        rr::invalid(std::string(stated_fixing_malformed));
                    msg.value = value;
                    msg.change_reason_code = word_of(body.change_reason_code);
                    msg.change_commentary = note_of(body.change_commentary);

                    const auto reply = forwarding::forward(req, session, msg);
                    if (!reply.success)
                        rr::refuse(
                            http_status::unprocessable_content, "invalid-request", reply.message);
                    return stated_answer(
                        ores::platform::time::datetime::to_iso8601_date(msg.fixing_date), "stated");
                });
            })
            .build();
    router->add_route(stated);
    registry->register_route(stated);

    const auto released =
        router->post("/api/marketdata/fixings/clear")
            .catalogue("web_post_marketdata_fixings_clear", "market-data", "fixings_clear", true)
            .body<clear_stated_fixing_body>()
            .summary("Release a fixing day the party stated")
            .description("The day stops being the party's, and the source's value shows again if "
                         "it holds one. The history keeps the value the statement replaced. A day "
                         "the party did not state is refused rather than removed, which is how a "
                         "day the platform observed is kept from this call's reach.")
            .tags({"marketdata"})
            .auth_required()
            .handler([&session](const http_request& req) -> boost::asio::awaitable<http_response> {
                co_return guarded<marketdata_messaging::clear_stated_fixing_request>([&] {
                    const auto body = rr::body_of<clear_stated_fixing_body>(
                        req,
                        {"item", "provider_code", "fixing_date"},
                        std::string(stated_fixing_malformed));
                    marketdata_messaging::clear_stated_fixing_request msg;
                    msg.item = word_of(body.item);
                    msg.provider_code = rr::trimmed(body.provider_code);
                    msg.fixing_date = day_of(body.fixing_date);

                    const auto reply = forwarding::forward(req, session, msg);
                    if (!reply.success)
                        rr::refuse(
                            http_status::unprocessable_content, "invalid-request", reply.message);
                    return stated_answer(
                        ores::platform::time::datetime::to_iso8601_date(msg.fixing_date),
                        "released");
                });
            })
            .build();
    router->add_route(released);
    registry->register_route(released);
}

}
