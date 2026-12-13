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

const std::string resolutions = "/api/surface-resolutions";
const std::string withdraw = "/api/surface-resolutions/withdraw";
const std::string calibrate = "/api/ir-vol-surfaces/calibrate";
const std::string publish = "/api/ir-vol-surfaces/publish";

const std::string blueprint = "00000000-0000-0000-0000-0000000b1001";
const std::string as_of = "2031-03-05T18:00:00Z";

/// A resolution as the screen sends it, with one member replaced.
std::string resolution_with(const std::string& member, const std::string& value) {
    const auto one = [&](const std::string& name, const std::string& stated) {
        return "\"" + name + "\":\"" + (name == member ? value : stated) + "\"";
    };
    return "{" + one("surface_kind", "ir_vol_surface") + "," + one("blueprint_id", blueprint) +
           "," + one("as_of", as_of) + "," + one("resolution_kind", "exclude_quote") + "," +
           one("target",
               "oresmd://ir/USD?type=quote&instrument=swaption&quote=rate_nvol&expiry=10Y&term=2Y"
               "&dimension=Smile&strike_level=-1") +
           "," + one("reason_code", "surface.outlier_quote") + "," +
           one("commentary", "The quote is far from the rest of the smile.") + "}";
}

/// A body with a mark stated before its reason, as the screen sends an override.
std::string with_value(std::string body, const std::string& value) {
    const auto at = body.find("\"reason_code\"");
    body.insert(at, "\"value\":" + value + ",");
    return body;
}

http_response posted(const std::string& address, const std::string& body) {
    http_request req;
    req.body = body;
    return answer_at<marketdata_routes>(http_method::post, address, req, address);
}

http_response listed(const std::string& blueprint_id, const std::string& at) {
    http_request req;
    if (!blueprint_id.empty())
        req.query_params["blueprint_id"] = blueprint_id;
    if (!at.empty())
        req.query_params["as_of"] = at;
    return answer_at<marketdata_routes>(http_method::get, resolutions, req, resolutions);
}

}

TEST_CASE("a_surface_resolution_and_its_calibration_reach_the_service",
          "[surface_resolution_routes]") {
    auto lg(make_logger(test_suite));
    ORES_LOG_SEV(lg, info) << "Testing the surface resolution routes with no service behind them";

    const auto surface = R"({"blueprint_id":")" + blueprint + R"(","as_of":")" + as_of + R"("})";
    CHECK(posted(calibrate, surface).status == http_status::bad_gateway);
    CHECK(posted(publish, surface).status == http_status::bad_gateway);
    CHECK(listed(blueprint, as_of).status == http_status::bad_gateway);
    CHECK(posted(resolutions, resolution_with("", "")).status == http_status::bad_gateway);
    CHECK(posted(resolutions, resolution_with("target", "")).status == http_status::bad_gateway);
    CHECK(posted(resolutions,
                 with_value(resolution_with("resolution_kind", "override_mark"), "0.0142"))
              .status == http_status::bad_gateway);
    CHECK(posted(withdraw,
                 R"({"id":")" + blueprint +
                     R"(","reason_code":"surface.source_corrected","commentary":"Resent."})")
              .status == http_status::bad_gateway);
}

TEST_CASE("a_surface_resolution_that_is_not_one_is_refused_before_the_service",
          "[surface_resolution_routes]") {
    auto lg(make_logger(test_suite));
    ORES_LOG_SEV(lg, info) << "Testing the bodies the surface resolution routes take";

    CHECK(posted(resolutions, "").status == http_status::bad_request);
    for (const auto* member :
         {"surface_kind", "blueprint_id", "as_of", "resolution_kind", "reason_code", "commentary"})
        CHECK(posted(resolutions, resolution_with(member, " ")).status ==
              http_status::bad_request);
    CHECK(posted(resolutions, resolution_with("as_of", "the fifth")).status ==
          http_status::bad_request);
    CHECK(posted(resolutions,
                 with_value(resolution_with("", ""), "\"high\""))
              .status == http_status::bad_request);
    CHECK(posted(calibrate, R"({"blueprint_id":"usd"})").status == http_status::bad_request);
    CHECK(posted(calibrate,
                 R"({"blueprint_id":")" + blueprint + R"(","as_of":")" + as_of +
                     R"(","reason":"A calibration states none."})")
              .status == http_status::bad_request);
    CHECK(posted(withdraw, R"({"id":"","reason_code":"x","commentary":"y"})").status ==
          http_status::bad_request);
    CHECK(listed("", as_of).status == http_status::bad_request);
    CHECK(listed(blueprint, "").status == http_status::bad_request);
}
