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
#include "ores.http.api/domain/http_request.hpp"
#include "ores.http.api/domain/http_response.hpp"
#include "ores.http/routes/marketdata/curve_routes.hpp"
#include "ores.logging/logger.hpp"
#include "route_answer.hpp"
#include "test_suite.hpp"
#include <catch2/catch_test_macros.hpp>
#include <string>

using ores::http::domain::http_method;
using ores::http::domain::http_request;
using ores::http::domain::http_status;
using ores::http::routes::marketdata::curve_routes;
using ores::http::marketdata::tests::answer_at;
using namespace ores::logging;

namespace {

/// The identity every read of one curve takes, in the shape the screen sends it.
const std::string identity = R"({"asset":"ir","scope":"global","instrument_type":"curve",)"
                             R"("quote_type":"discount","party_id":"",)"
                             R"("provider_code":"","fields":[]})";

/// The body of one route, with the identity it names.
std::string with_identity(const std::string& members) {
    return "{\"series_identity\":" + identity + members + "}";
}

http_status curve_status(const std::string& address, const std::string& body) {
    http_request req;
    req.body = body;
    return answer_at<curve_routes>(http_method::post, address, req, address).status;
}

}

TEST_CASE("curves_refuse_a_body_they_do_not_read", "[curve]") {
    auto lg(make_logger(test_suite));
    ORES_LOG_SEV(lg, info) << "Testing the curve routes' bodies";

    CHECK(curve_status("/api/curves/series", "") == http_status::bad_request);
    CHECK(curve_status("/api/curves/series", R"({"series_identity":{}})") ==
          http_status::bad_request);
    CHECK(curve_status("/api/curves/series", with_identity(R"(,"colour":"red")")) ==
          http_status::bad_request);
    CHECK(curve_status(
              "/api/curves/snapshot",
              R"({"series_identity":{"asset":"ir","scope":"global","instrument_type":"curve",)"
              R"("quote_type":"discount","party_id":"not-an-id","provider_code":"",)"
              R"("fields":[]}})") == http_status::bad_request);
    CHECK(curve_status("/api/curves/compute", R"({"as_of":"2026-03-14"})") ==
          http_status::bad_request);
    CHECK(curve_status("/api/curves/compute",
                       R"({"bootstrap_config_id":"00000000-0000-0000-0000-0000000000a1",)"
                       R"("as_of":"not an instant"})") == http_status::bad_request);
}

TEST_CASE("curves_read_the_series_a_typed_identity_names", "[curve]") {
    auto lg(make_logger(test_suite));
    ORES_LOG_SEV(lg, info) << "Testing that a well-formed identity reaches the service";

    CHECK(curve_status("/api/curves/series", with_identity("")) == http_status::bad_gateway);
}

TEST_CASE("curves_refuse_a_slice_that_names_no_component", "[curve]") {
    auto lg(make_logger(test_suite));
    ORES_LOG_SEV(lg, info) << "Testing a slice's component";

    const auto slice = [](const std::string& field) {
        return with_identity(R"(,"component_field":")" + field +
                             R"(","component_value":"ATM",)"
                             R"("from_instant":"2026-03-14T00:00:00Z",)"
                             R"("to_instant":"2026-03-15T00:00:00Z")");
    };

    CHECK(curve_status("/api/curves/slice", slice("")) == http_status::bad_request);
    CHECK(curve_status("/api/curves/slice", slice(std::string(101, 'a'))) ==
          http_status::bad_request);
}

TEST_CASE("curves_refuse_a_slice_whose_range_ends_before_it_starts", "[curve]") {
    auto lg(make_logger(test_suite));
    ORES_LOG_SEV(lg, info) << "Testing a slice's range";

    const auto slice = [](const std::string& from, const std::string& to) {
        return with_identity(R"(,"component_field":"strike_label","component_value":"ATM",)"
                             R"("from_instant":")" +
                             from + R"(","to_instant":")" + to + R"(")");
    };

    CHECK(
        curve_status("/api/curves/slice", slice("2026-03-15T00:00:00Z", "2026-03-14T00:00:00Z")) ==
        http_status::bad_request);
    CHECK(
        curve_status("/api/curves/slice", slice("2026-03-14T00:00:00Z", "2026-03-15T00:00:00Z")) ==
        http_status::bad_gateway);
}

TEST_CASE("curves_refuse_an_evolution_that_names_no_instant", "[curve]") {
    auto lg(make_logger(test_suite));
    ORES_LOG_SEV(lg, info) << "Testing an evolution without a range";

    CHECK(curve_status("/api/curves/evolution", with_identity("")) == http_status::bad_request);
    CHECK(curve_status("/api/curves/evolution",
                       with_identity(R"(,"from_instant":"2026-03-14T00:00:00Z")")) ==
          http_status::bad_request);
    CHECK(curve_status("/api/curves/evolution",
                       with_identity(R"(,"instants":["2026-03-14T00:00:00Z"])")) ==
          http_status::bad_gateway);
}

TEST_CASE("curves_refuse_a_point_that_states_no_reason", "[curve]") {
    auto lg(make_logger(test_suite));
    ORES_LOG_SEV(lg, info) << "Testing a keyed manual point";

    const auto with_point = [](const std::string& tail) {
        return with_identity(R"(,"coordinates":["5Y"],"value":"1.25")" + tail);
    };
    CHECK(curve_status("/api/curves/manual-point", with_point("")) == http_status::bad_request);
    CHECK(curve_status("/api/curves/manual-point",
                       with_point(R"(,"change_reason_code":"manual.override")")) ==
          http_status::bad_request);
    CHECK(curve_status("/api/curves/manual-point",
                       with_identity(R"(,"coordinates":[],"value":"1.25",)"
                                     R"("change_reason_code":"manual.override",)"
                                     R"("change_commentary":"A correction.")")) ==
          http_status::bad_request);
    CHECK(curve_status("/api/curves/manual-point",
                       with_point(R"(,"change_reason_code":"manual.override",)"
                                  R"("change_commentary":"A correction.")")) ==
          http_status::bad_gateway);
    CHECK(curve_status("/api/curves/manual-point/clear",
                       with_identity(R"(,"coordinates":["5Y"])")) == http_status::bad_gateway);
}

TEST_CASE("curves_refuse_a_page_that_asks_for_nothing", "[curve]") {
    auto lg(make_logger(test_suite));
    ORES_LOG_SEV(lg, info) << "Testing a published list's page";

    CHECK(curve_status("/api/curves/published", R"({"limit":0})") == http_status::bad_request);
    CHECK(curve_status("/api/curves/published", R"({"offset":-1})") == http_status::bad_request);
    CHECK(curve_status("/api/curves/published", R"({"request_id_one_of":["not-an-id"]})") ==
          http_status::bad_request);
    CHECK(curve_status("/api/curves/published", R"({"publish_id_one_of":["not-an-id"]})") ==
          http_status::bad_request);
    CHECK(curve_status("/api/curves/published",
                       R"({"publish_id_one_of":["00000000-0000-7000-8000-0000000000a1"]})") ==
          http_status::bad_gateway);
    CHECK(curve_status("/api/curves/published", "{}") == http_status::bad_gateway);
    CHECK(curve_status("/api/curves/published-sets", R"({"series_id":""})") ==
          http_status::bad_request);
    CHECK(curve_status("/api/curves/published-sets",
                       R"({"series_id":"00000000-0000-7000-8000-0000000000a1","limit":21})") ==
          http_status::bad_request);
}

TEST_CASE("curves_refuse_a_withdrawal_that_names_no_set", "[curve]") {
    auto lg(make_logger(test_suite));
    ORES_LOG_SEV(lg, info) << "Testing a withdrawal's body";

    CHECK(curve_status("/api/curves/published/withdraw", R"({"reason_code":"system.retired"})") ==
          http_status::bad_request);
    CHECK(curve_status("/api/curves/published/withdraw",
                       R"({"publish_id":"00000000-0000-0000-0000-0000000000a1"})") ==
          http_status::bad_request);
    CHECK(curve_status("/api/curves/published/withdraw",
                       R"({"publish_id":"00000000-0000-0000-0000-0000000000a1",)"
                       R"("reason_code":"system.retired"})") == http_status::bad_gateway);
}

TEST_CASE("curves_refuse_a_series_set_larger_than_a_page", "[curve]") {
    auto lg(make_logger(test_suite));
    ORES_LOG_SEV(lg, info) << "Testing the read of the series a blueprint names";

    std::string ids;
    for (int at = 0; at < 201; ++at) {
        ids += (at == 0 ? "" : ",") + std::string(R"("00000000-0000-0000-0000-0000000000f1")");
    }
    CHECK(curve_status("/api/curves/series-by-id", "{\"ids\":[" + ids + "]}") ==
          http_status::bad_request);
}

TEST_CASE("curves_refuse_a_published_set_that_names_no_series", "[curve]") {
    auto lg(make_logger(test_suite));
    ORES_LOG_SEV(lg, info) << "Testing a published set's series";

    CHECK(curve_status("/api/curves/published-sets", R"({"series_id":"not-an-id"})") ==
          http_status::bad_request);
    CHECK(curve_status("/api/curves/published-sets",
                       R"({"series_id":"00000000-0000-0000-0000-0000000000f1"})") ==
          http_status::bad_gateway);
}

TEST_CASE("curves_read_the_series_of_a_party_without_asking_for_ids", "[curve]") {
    auto lg(make_logger(test_suite));
    ORES_LOG_SEV(lg, info) << "Testing a read of the party's series";

    CHECK(curve_status("/api/curves/series-by-id", "{}") == http_status::bad_gateway);
    CHECK(curve_status("/api/curves/series-by-id", R"({"ids":["not-an-id"]})") ==
          http_status::bad_request);
    CHECK(curve_status("/api/curves/series-list", "{}") == http_status::bad_gateway);
    CHECK(curve_status("/api/curves/fx-forward-ladder", R"({"pair_code":"EUR/USD"})") ==
          http_status::bad_request);
}

TEST_CASE("curves_read_the_families_of_a_currency_or_of_none", "[curve]") {
    auto lg(make_logger(test_suite));
    ORES_LOG_SEV(lg, info) << "Testing the read of a currency's curve families";

    const std::string address = "/api/curves/families";
    CHECK(curve_status(address, "") == http_status::bad_gateway);
    CHECK(curve_status(address, "{}") == http_status::bad_gateway);
    CHECK(curve_status(address, R"({"currency_code":"USD"})") == http_status::bad_gateway);
    CHECK(curve_status(address, R"({"currency_code":"usd"})") == http_status::bad_request);
    CHECK(curve_status(address, R"({"currency_code":"USDX"})") == http_status::bad_request);
    CHECK(curve_status(address, R"({"party_id":"not-an-id"})") == http_status::bad_request);
    CHECK(curve_status(address, R"({"colour":"red"})") == http_status::bad_request);
}

TEST_CASE("curves_refuse_a_family_build_that_names_no_currency", "[curve]") {
    auto lg(make_logger(test_suite));
    ORES_LOG_SEV(lg, info) << "Testing a family build's body";

    const std::string address = "/api/curves/families/build";
    CHECK(curve_status(address, "") == http_status::bad_request);
    CHECK(curve_status(address, "{}") == http_status::bad_request);
    CHECK(curve_status(address, R"({"currency_code":""})") == http_status::bad_request);
    CHECK(curve_status(address, R"({"currency_code":"USD"})") == http_status::bad_gateway);
}

TEST_CASE("curves_refuse_a_member_that_names_no_blueprint", "[curve]") {
    auto lg(make_logger(test_suite));
    ORES_LOG_SEV(lg, info) << "Testing the check and the add of a family's member";

    const std::string blueprints = R"("anchor_config_id":"11111111-2222-4333-8444-555555555555",)"
                                   R"("source_config_id":"11111111-2222-4333-8444-666666666666")";
    const std::string check = "/api/curves/families/check-member";
    CHECK(curve_status(check, "{}") == http_status::bad_request);
    CHECK(curve_status(check, R"({"anchor_config_id":"11111111-2222-4333-8444-555555555555"})") ==
          http_status::bad_request);
    CHECK(curve_status(check, "{" + blueprints + "}") == http_status::bad_gateway);

    const std::string add = "/api/curves/families/add-member";
    const std::string intent = R"(,"intent":{"reason_code":"common.new_record"})";
    CHECK(curve_status(add, R"({"name":"X","intent":{"reason_code":"common.new_record"}})") ==
          http_status::bad_request);
    CHECK(curve_status(add, "{" + blueprints + R"(,"name":"usd libor")" + intent + "}") ==
          http_status::bad_request);
    CHECK(curve_status(add, "{" + blueprints + R"(,"name":"USD-LIBOR-3M"})") ==
          http_status::bad_request);
    CHECK(curve_status(add, "{" + blueprints + R"(,"name":"USD-LIBOR-3M")" + intent + "}") ==
          http_status::bad_gateway);
}

TEST_CASE("curves_refuse_a_member_removal_that_states_no_reason", "[curve]") {
    auto lg(make_logger(test_suite));
    ORES_LOG_SEV(lg, info) << "Testing a member removal's body";

    const std::string address = "/api/curves/families/remove-member";
    const std::string member = R"({"config_id":"11111111-2222-4333-8444-555555555555")";
    CHECK(curve_status(address, R"({"intent":{"reason_code":"common.other"}})") ==
          http_status::bad_request);
    CHECK(curve_status(address, member + "}") == http_status::bad_request);
    CHECK(curve_status(address, member + R"(,"intent":{"reason_code":" "}})") ==
          http_status::bad_request);
    CHECK(curve_status(address, member + R"(,"intent":{"reason_code":"common.other"}})") ==
          http_status::bad_gateway);
}
