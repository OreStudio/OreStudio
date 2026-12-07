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
#include "ores.http/routes/marketdata/party_fixing_routes.hpp"
#include "ores.http.api/domain/http_request.hpp"
#include "ores.http.api/domain/http_response.hpp"
#include "ores.http.api/net/record_routes.hpp"
#include "ores.http.nats/forwarding.hpp"
#include "ores.marketdata.api/messaging/party_fixing_operation_protocol.hpp"
#include "ores.utility/codec/json_codec.hpp"
#include "ores.utility/codec/text_form.hpp"
#include <boost/asio/awaitable.hpp>
#include <boost/uuid/string_generator.hpp>
#include <boost/uuid/uuid_io.hpp>
#include <chrono>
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

namespace party_fixings {

/// What a statement states when the body is not the shape the screen sends.
constexpr std::string_view statement_malformed =
    "A party's fixing names the fixing by its oresmd address, the day, the value, the reason and "
    "an explanation, and may name the party.";

/// What a withdrawal states when the body is not the shape the screen sends.
constexpr std::string_view withdrawal_malformed =
    "A withdrawal names the request of the fixing to take out of force, the reason and an "
    "explanation.";

/// What the list states when its address names a party that is not an id.
constexpr std::string_view party_malformed = "A party is named by its id.";

/// The body a screen sends to state a party's fixing.
struct state_body {
    std::string party_id;
    std::string oresmd_uri;
    std::string fixing_date;
    std::string value;
    std::string reason_code;
    std::string explanation;
};

/// The body a screen sends to take an authorised fixing out of force.
struct withdraw_body {
    std::string fixing_request_id;
    std::string reason_code;
    std::string explanation;
};

[[nodiscard]] constexpr auto wire_fields(std::type_identity<state_body>) {
    using ores::utility::codec::field;
    return ores::utility::codec::field_list{field{"party_id", &state_body::party_id},
                                            field{"oresmd_uri", &state_body::oresmd_uri},
                                            field{"fixing_date", &state_body::fixing_date},
                                            field{"value", &state_body::value},
                                            field{"reason_code", &state_body::reason_code},
                                            field{"explanation", &state_body::explanation}};
}

[[nodiscard]] constexpr auto wire_fields(std::type_identity<withdraw_body>) {
    using ores::utility::codec::field;
    return ores::utility::codec::field_list{
        field{"fixing_request_id", &withdraw_body::fixing_request_id},
        field{"reason_code", &withdraw_body::reason_code},
        field{"explanation", &withdraw_body::explanation}};
}

/// An id a caller states, in its canonical form, or empty when it may be absent.
///
/// The length is what holds the caller to the hyphenated form: the parser alone
/// also takes braces and an id with no hyphens.
std::string id_of(const std::string& raw, bool required, std::string_view sentence) {
    const auto value = rr::trimmed(raw);
    if (value.empty()) {
        if (required)
            rr::invalid(std::string(sentence));
        return {};
    }
    if (value.size() != 36)
        rr::invalid(std::string(sentence));
    try {
        return boost::uuids::to_string(boost::uuids::string_generator{}(value));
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

/// The day a caller states, as the wire writes a date.
std::chrono::year_month_day day_of(const std::string& raw) {
    std::chrono::year_month_day day;
    try {
        day = ores::utility::codec::text_form<std::chrono::year_month_day>::from_text(
            rr::trimmed(raw));
    } catch (const std::exception&) {
        rr::invalid(std::string(statement_malformed));
    }
    if (!day.ok())
        rr::invalid(std::string(statement_malformed));
    return day;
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

void party_fixing_routes::register_routes(
    std::shared_ptr<ores::http::net::router> router,
    std::shared_ptr<ores::http::openapi::endpoint_registry> registry,
    nats_client& session) {
    using forwarding::guarded;
    using namespace party_fixings;
    const auto add = [&](ores::http::net::route_builder builder) {
        const auto built = builder.tags({"market-data"}).auth_required().build();
        router->add_route(built);
        registry->register_route(built);
    };

    add(router->get("/api/party-fixings")
            .catalogue("web_get_party_fixings", "market-data", "party_fixings", false)
            .summary("The fixings a party stated, with the state each stands in")
            .description("One row for each fixing the party stated, the latest day first. The "
                         "state says whether the fixing waits on a second person, is in force, "
                         "was replaced by a later statement of its day, was taken out of force "
                         "by a withdrawal, or how its request closed. A row a withdrawal names "
                         "states that request and its state. The asset class narrows the list "
                         "to the fixings of one desk, and each row states its class. A session "
                         "that works in parties is answered for those parties alone.")
            .query_param("party_id", "string", "", false, "The party, or empty for the session's")
            .query_param("asset_class", "string", "", false, "fx or ir, or empty for every class")
            .handler([&session](const http_request& req) -> boost::asio::awaitable<http_response> {
                co_return guarded<marketdata_messaging::list_party_fixing_states_request>([&] {
                    rr::refuse_unknown_params(req, {"party_id", "asset_class"});
                    marketdata_messaging::list_party_fixing_states_request msg;
                    msg.party_id = id_of(req.get_query_param("party_id"), false, party_malformed);
                    msg.asset_class = req.get_query_param("asset_class");
                    return answer_of(forwarding::forward(req, session, msg));
                });
            }));

    add(router->post("/api/party-fixings")
            .catalogue("web_post_party_fixings", "market-data", "state", true)
            .body<state_body>()
            .summary("States the value a party fixes a day at, for a second person to authorise")
            .description("The fixing is not in force when this answers: the answer names the "
                         "approval request the statement raised and the state it was raised in, "
                         "and the fixing is in force when a person who is not the caller "
                         "approves that request. A day that already has a statement waiting is "
                         "refused, and the refusal names the request that waits. The platform's "
                         "own observation of the day is not written.")
            .handler([&session](const http_request& req) -> boost::asio::awaitable<http_response> {
                co_return guarded<marketdata_messaging::state_party_fixing_request>([&] {
                    const auto body =
                        rr::lenient_body_of<state_body>(req,
                                                        {"party_id",
                                                         "oresmd_uri",
                                                         "fixing_date",
                                                         "value",
                                                         "reason_code",
                                                         "explanation"},
                                                        std::string(statement_malformed));
                    marketdata_messaging::state_party_fixing_request msg;
                    msg.party_id = id_of(body.party_id, false, statement_malformed);
                    msg.oresmd_uri = text_of(body.oresmd_uri, 500, statement_malformed);
                    msg.fixing_date = day_of(body.fixing_date);
                    msg.value = text_of(body.value, 100, statement_malformed);
                    msg.reason_code = text_of(body.reason_code, 100, statement_malformed);
                    msg.explanation = text_of(body.explanation, 2000, statement_malformed);
                    return answer_of(forwarding::forward(req, session, msg));
                });
            }));

    add(router->post("/api/party-fixings/withdraw")
            .catalogue("web_post_party_fixings_withdraw", "market-data", "withdraw", true)
            .body<withdraw_body>()
            .summary("Asks for an authorised party fixing to be taken out of force")
            .description("The fixing stays in force when this answers: the answer names the "
                         "approval request the withdrawal raised, and the fixing leaves force "
                         "when a person who is not the caller approves it. A fixing that is not "
                         "in force, and a fixing a withdrawal already names, are refused, and "
                         "the refusal says which it found.")
            .handler([&session](const http_request& req) -> boost::asio::awaitable<http_response> {
                co_return guarded<marketdata_messaging::withdraw_party_fixing_request>([&] {
                    const auto body = rr::lenient_body_of<withdraw_body>(
                        req,
                        {"fixing_request_id", "reason_code", "explanation"},
                        std::string(withdrawal_malformed));
                    marketdata_messaging::withdraw_party_fixing_request msg;
                    msg.fixing_request_id =
                        id_of(body.fixing_request_id, true, withdrawal_malformed);
                    msg.reason_code = text_of(body.reason_code, 100, withdrawal_malformed);
                    msg.explanation = text_of(body.explanation, 2000, withdrawal_malformed);
                    return answer_of(forwarding::forward(req, session, msg));
                });
            }));
}

}
