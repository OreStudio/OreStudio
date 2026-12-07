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
#include "ores.http/routes/marketdata/surface_routes.hpp"
#include "ores.logging/logger.hpp"
#include "route_answer.hpp"
#include "test_suite.hpp"
#include <catch2/catch_test_macros.hpp>
#include <string>

using ores::http::domain::http_method;
using ores::http::domain::http_request;
using ores::http::domain::http_status;
using ores::http::routes::marketdata::surface_routes;
using ores::http::marketdata::tests::answer_at;
using namespace ores::logging;

namespace {

const std::string set_id = "00000000-0000-7000-8000-0000000000a1";

http_status surface_status(const std::string& address, const std::string& body) {
    http_request req;
    req.body = body;
    return answer_at<surface_routes>(http_method::post, address, req, address).status;
}

/// A body that names @p count sets, each a well-formed id.
std::string naming_sets(std::size_t count) {
    std::string ids;
    for (std::size_t i = 0; i < count; ++i)
        ids += (i == 0 ? "\"" : ",\"") + set_id + "\"";
    return "{\"publish_id_one_of\":[" + ids + "]}";
}

}

TEST_CASE("surface_lists_read_the_sets_named_by_id_and_refuse_what_is_no_id", "[surface]") {
    auto lg(make_logger(test_suite));
    ORES_LOG_SEV(lg, info) << "Testing the id filter of the surface list routes";

    for (const std::string address :
         {"/api/fx-vol-surfaces/published", "/api/ir-vol-surfaces/published"}) {
        CAPTURE(address);
        CHECK(surface_status(address, R"({"publish_id_one_of":["not-an-id"]})") ==
              http_status::bad_request);
        CHECK(surface_status(address, R"({"publish_id_one_of":"one"})") ==
              http_status::bad_request);
        CHECK(surface_status(address, naming_sets(501)) == http_status::bad_request);
        CHECK(surface_status(address, naming_sets(500)) == http_status::bad_gateway);
        CHECK(surface_status(address, naming_sets(1)) == http_status::bad_gateway);
        CHECK(surface_status(address, "{}") == http_status::bad_gateway);
    }
}
