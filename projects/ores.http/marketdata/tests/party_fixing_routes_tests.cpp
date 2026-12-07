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
#include "ores.http/routes/marketdata/marketdata_routes.hpp"
#include "ores.logging/logger.hpp"
#include "route_answer.hpp"
#include "test_suite.hpp"
#include <catch2/catch_test_macros.hpp>
#include <string>

using ores::http::domain::http_method;
using ores::http::domain::http_request;
using ores::http::domain::http_response;
using ores::http::domain::http_status;
using ores::http::marketdata::tests::answer_at;
using ores::http::routes::marketdata::marketdata_routes;
using namespace ores::logging;

namespace {

const std::string list_pattern = "/api/party-fixings";
const std::string withdraw_pattern = "/api/party-fixings/withdraw";

const std::string fixing_request = "00000000-0000-0000-0000-0000000a7001";

/// A statement as the screen sends it, with one member replaced.
std::string statement_with(const std::string& member, const std::string& value) {
    const auto one = [&](const std::string& name, const std::string& stated) {
        return "\"" + name + "\":\"" + (name == member ? value : stated) + "\"";
    };
    return "{" + one("party_id", "") + "," +
           one("oresmd_uri", "oresmd://ir/USD?type=fixing&index=ibor&name=SOFR&tenor=1M") + "," +
           one("fixing_date", "2031-03-05") + "," + one("value", "0.0431") + "," +
           one("reason_code", "fixing.not_published") + "," +
           one("explanation", "Taken from the publisher's page by hand.") + "}";
}

http_response posted(const std::string& address, const std::string& body) {
    http_request req;
    req.body = body;
    return answer_at<marketdata_routes>(http_method::post, address, req, address);
}

http_response listed(const std::string& name, const std::string& value) {
    http_request req;
    if (!name.empty())
        req.query_params[name] = value;
    return answer_at<marketdata_routes>(http_method::get, list_pattern, req, list_pattern);
}

}

TEST_CASE("a_partys_fixings_are_listed_for_a_party_named_by_its_id", "[party_fixing_routes]") {
    auto lg(make_logger(test_suite));
    ORES_LOG_SEV(lg, info) << "Testing the address a party's fixings are listed at";

    const auto not_an_id = listed("party_id", "acme");
    CHECK(not_an_id.status == http_status::bad_request);
    CHECK(not_an_id.body.find("A party is named by its id.") != std::string::npos);

    const auto unknown = listed("asOf", "2031-03-05");
    CHECK(unknown.status == http_status::bad_request);
    CHECK(unknown.body.find("asOf") != std::string::npos);
}

TEST_CASE("a_partys_fixings_reach_the_service", "[party_fixing_routes]") {
    auto lg(make_logger(test_suite));
    ORES_LOG_SEV(lg, info) << "Testing the party fixing routes with no service behind them";

    CHECK(listed("", "").status == http_status::bad_gateway);
    CHECK(listed("asset_class", "fx").status == http_status::bad_gateway);
    CHECK(listed("party_id", "00000000-0000-0000-0000-0000000a0bad").status ==
          http_status::bad_gateway);
    CHECK(posted(list_pattern, statement_with("", "")).status == http_status::bad_gateway);
    CHECK(posted(withdraw_pattern,
                 R"({"fixing_request_id":")" + fixing_request +
                     R"(","reason_code":"fixing.stated_in_error",)"
                     R"("explanation":"The value was mistyped."})")
              .status == http_status::bad_gateway);
}

TEST_CASE("a_statement_that_is_not_one_is_refused_before_the_service", "[party_fixing_routes]") {
    auto lg(make_logger(test_suite));
    ORES_LOG_SEV(lg, info) << "Testing the body a party's fixing is stated with";

    CHECK(posted(list_pattern, "").status == http_status::bad_request);
    CHECK(posted(list_pattern, R"({"value":"0.0431"})").status == http_status::bad_request);
    for (const auto* member : {"oresmd_uri", "value", "reason_code", "explanation"})
        CHECK(posted(list_pattern, statement_with(member, " ")).status == http_status::bad_request);
    CHECK(posted(list_pattern, statement_with("fixing_date", "the fifth")).status ==
          http_status::bad_request);
    CHECK(posted(list_pattern, statement_with("party_id", "acme")).status ==
          http_status::bad_request);

    const auto refused = posted(list_pattern, statement_with("fixing_date", ""));
    CHECK(refused.status == http_status::bad_request);
    CHECK(refused.body.find("oresmd address") != std::string::npos);
}

TEST_CASE("a_withdrawal_that_names_no_fixing_is_refused_before_the_service",
          "[party_fixing_routes]") {
    auto lg(make_logger(test_suite));
    ORES_LOG_SEV(lg, info) << "Testing the body a party's fixing is withdrawn with";

    CHECK(posted(withdraw_pattern, "").status == http_status::bad_request);
    CHECK(posted(withdraw_pattern,
                 R"({"fixing_request_id":"","reason_code":"fixing.stated_in_error",)"
                 R"("explanation":"The value was mistyped."})")
              .status == http_status::bad_request);
    CHECK(posted(withdraw_pattern,
                 R"({"fixing_request_id":"the first one","reason_code":"fixing.stated_in_error",)"
                 R"("explanation":"The value was mistyped."})")
              .status == http_status::bad_request);

    const auto no_reason = posted(withdraw_pattern,
                                  R"({"fixing_request_id":")" + fixing_request +
                                      R"(","reason_code":"","explanation":"Mistyped."})");
    CHECK(no_reason.status == http_status::bad_request);
    CHECK(no_reason.body.find("take out of force") != std::string::npos);
}
