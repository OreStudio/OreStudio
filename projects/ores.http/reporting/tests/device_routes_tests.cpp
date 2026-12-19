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
#include "ores.http/routes/reporting/device_routes.hpp"
#include "route_answer.hpp"
#include <catch2/catch_test_macros.hpp>
#include <string>

using ores::http::domain::http_method;
using ores::http::domain::http_request;
using ores::http::domain::http_status;
using ores::http::routes::reporting::device_routes;

namespace {

const std::string pattern = "/api/reporting/parties/{id}/device";
const std::string a_party = "00000000-0000-0000-0000-0000000000a1";

http_status answer(http_method method, const std::string& party, const std::string& body = "") {
    http_request req;
    req.body = body;
    return ores::http::reporting::tests::answer_at<device_routes>(
               method, "/api/reporting/parties/" + party + "/device", req, pattern)
        .status;
}

}

TEST_CASE("a_switch_refuses_a_device_that_does_not_exist", "[device]") {
    CHECK(answer(http_method::put, a_party, R"({"device":"cuda"})") == http_status::bad_request);
    CHECK(answer(http_method::put, a_party, "{}") == http_status::bad_request);
}

TEST_CASE("a_switch_to_each_device_reaches_the_settings_service", "[device]") {
    for (const std::string device : {"cpu", "gpu_double", "gpu_single"}) {
        INFO(device);
        CHECK(answer(http_method::put, a_party, "{\"device\":\"" + device + "\"}") ==
              http_status::bad_gateway);
    }
}

TEST_CASE("the_device_of_a_party_is_read_by_the_id_of_the_party", "[device]") {
    CHECK(answer(http_method::get, "not-an-id") == http_status::bad_request);
    CHECK(answer(http_method::get, a_party) == http_status::bad_gateway);
}
