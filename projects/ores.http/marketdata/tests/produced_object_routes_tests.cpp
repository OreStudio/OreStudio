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
#include "ores.http/routes/marketdata/produced_object_routes.hpp"
#include "ores.logging/logger.hpp"
#include "route_answer.hpp"
#include "test_suite.hpp"
#include <catch2/catch_test_macros.hpp>
#include <string>

using ores::http::domain::http_method;
using ores::http::domain::http_request;
using ores::http::domain::http_status;
using ores::http::routes::marketdata::produced_object_routes;
using ores::http::marketdata::tests::answer_at;
using namespace ores::logging;

namespace {

const std::string address = "/api/marketdata/produced-objects";

http_status produced_objects_status(const std::string& body) {
    http_request req;
    req.body = body;
    return answer_at<produced_object_routes>(http_method::post, address, req, address).status;
}

}

TEST_CASE("produced_objects_refuse_a_filter_they_do_not_have", "[produced_objects]") {
    auto lg(make_logger(test_suite));
    ORES_LOG_SEV(lg, info) << "Testing the filters of the produced objects";

    CHECK(produced_objects_status(R"({"health":"blue"})") == http_status::bad_request);
    CHECK(produced_objects_status(R"({"kind":"swap"})") == http_status::bad_request);
    CHECK(produced_objects_status(R"({"asset_class":"credit"})") == http_status::bad_request);
    CHECK(produced_objects_status(R"({"party_id":"not-an-id"})") == http_status::bad_request);
    CHECK(produced_objects_status(R"({"party_id":"zzzzzzzz-zzzz-zzzz-zzzz-zzzzzzzzzzzz"})") ==
          http_status::bad_request);
    CHECK(produced_objects_status(R"({"search":")" + std::string(201, 'a') + R"("})") ==
          http_status::bad_request);
    CHECK(produced_objects_status(R"({"desk":"rates"})") == http_status::bad_request);
}

TEST_CASE("produced_objects_refuse_a_page_that_asks_for_nothing", "[produced_objects]") {
    auto lg(make_logger(test_suite));
    ORES_LOG_SEV(lg, info) << "Testing the page of the produced objects";

    CHECK(produced_objects_status(R"({"limit":0})") == http_status::bad_request);
    CHECK(produced_objects_status(R"({"limit":501})") == http_status::bad_request);
    CHECK(produced_objects_status(R"({"offset":-1})") == http_status::bad_request);
}

TEST_CASE("produced_objects_forward_a_read_that_names_every_filter", "[produced_objects]") {
    auto lg(make_logger(test_suite));
    ORES_LOG_SEV(lg, info) << "Testing a whole read of the produced objects";

    CHECK(produced_objects_status("{}") == http_status::bad_gateway);
    CHECK(produced_objects_status(R"({"asset_class":"fx","kind":"fx_vol_surface","health":"amber",)"
                                  R"("search":"EUR","offset":0,"limit":500})") ==
          http_status::bad_gateway);
}
