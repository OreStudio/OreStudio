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
#include "ores.http/routes/reporting/run_routes.hpp"
#include "ores.logging/logger.hpp"
#include "route_answer.hpp"
#include "test_suite.hpp"
#include <boost/uuid/string_generator.hpp>
#include <catch2/catch_test_macros.hpp>
#include <string>

using ores::http::domain::http_method;
using ores::http::domain::http_request;
using ores::http::domain::http_status;
using ores::http::routes::reporting::run_routes;
using ores::http::reporting::tests::answer_at;
using namespace ores::logging;

namespace {

const auto runs_definition = "00000000-0000-0000-0000-0000000000a1";
const auto runs_run = "00000000-0000-0000-0000-0000000000c1";

}

TEST_CASE("reports_refuse_a_run_address_that_names_no_definition", "[report]") {
    auto lg(make_logger(test_suite));
    ORES_LOG_SEV(lg, info) << "Testing the run routes' addresses";

    const auto status =
        [](http_method method, const std::string& address, const std::string& pattern) {
            return answer_at<run_routes>(method, address, http_request{}, pattern).status;
        };
    CHECK(status(http_method::post,
                 "/api/reporting/reports/not-an-id/run",
                 "/api/reporting/reports/{id}/run") == http_status::bad_request);
    CHECK(status(http_method::get,
                 "/api/reporting/reports/not-an-id/runs",
                 "/api/reporting/reports/{id}/runs") == http_status::bad_request);
    CHECK(status(http_method::get,
                 "/api/reporting/reports/" + std::string(runs_definition) + "/runs",
                 "/api/reporting/reports/{id}/runs") == http_status::bad_gateway);
}

TEST_CASE("reports_refuse_a_run_started_by_a_token_that_names_no_tenant", "[report]") {
    auto lg(make_logger(test_suite));
    ORES_LOG_SEV(lg, info) << "Testing a run start without a tenant";

    http_request req;
    req.authenticated_user.emplace();

    CHECK(answer_at<run_routes>(http_method::post,
                                "/api/reporting/reports/" + std::string(runs_definition) + "/run",
                                req,
                                "/api/reporting/reports/{id}/run")
              .status == http_status::bad_request);
}

TEST_CASE("reports_refuse_a_run_page_for_an_address_that_is_no_id", "[report]") {
    auto lg(make_logger(test_suite));
    ORES_LOG_SEV(lg, info) << "Testing a run's page and its problems";

    const auto status = [](const std::string& address, const std::string& pattern) {
        return answer_at<run_routes>(http_method::get, address, http_request{}, pattern).status;
    };
    CHECK(status("/api/reporting/runs/not-an-id", "/api/reporting/runs/{id}") ==
          http_status::bad_request);
    CHECK(status("/api/reporting/runs/not-an-id/errors", "/api/reporting/runs/{id}/errors") ==
          http_status::bad_request);
    CHECK(status("/api/reporting/runs/" + std::string(runs_run), "/api/reporting/runs/{id}") ==
          http_status::bad_gateway);
    CHECK(status("/api/reporting/runs/" + std::string(runs_run) + "/errors",
                 "/api/reporting/runs/{id}/errors") == http_status::bad_gateway);
    CHECK(status("/api/reporting/runs/not-an-id/readiness", "/api/reporting/runs/{id}/readiness") ==
          http_status::bad_request);
    CHECK(status("/api/reporting/runs/" + std::string(runs_run) + "/readiness",
                 "/api/reporting/runs/{id}/readiness") == http_status::bad_gateway);
}

TEST_CASE("runs_read_newest_first_and_a_run_with_no_start_last", "[run]") {
    auto lg(make_logger(test_suite));
    ORES_LOG_SEV(lg, info) << "Testing the order the runs of a report are read in";

    const auto at = [](int day) {
        return std::optional<std::chrono::system_clock::time_point>{
            std::chrono::system_clock::time_point{
                std::chrono::sys_days{std::chrono::year{2026} / std::chrono::March / day}}};
    };
    const auto run = [&](const char* id,
                         std::optional<std::chrono::system_clock::time_point> started) {
        run_routes::run_view row;
        row.id = boost::uuids::string_generator()(id);
        row.name = id;
        row.health = "completed clean";
        row.state_name = "Succeeded";
        row.started_at = started;
        return row;
    };

    const auto answer =
        run_routes::runs_json({run("00000000-0000-0000-0000-0000000000a1", at(14)),
                               run("00000000-0000-0000-0000-0000000000a2", std::nullopt),
                               run("00000000-0000-0000-0000-0000000000a3", at(16))});

    CHECK(answer.find("00000000-0000-0000-0000-0000000000a3") <
          answer.find("00000000-0000-0000-0000-0000000000a1"));
    CHECK(answer.find("00000000-0000-0000-0000-0000000000a1") <
          answer.find("00000000-0000-0000-0000-0000000000a2"));
    CHECK(answer.find(R"("state_name":"Succeeded")") != std::string::npos);
    CHECK(answer.find(R"("health":"completed clean")") != std::string::npos);
    CHECK(answer.find(R"("duration_ms":null)") != std::string::npos);
}

TEST_CASE("what_a_run_left_out_is_stated_book_by_book", "[run]") {
    auto lg(make_logger(test_suite));
    ORES_LOG_SEV(lg, info) << "Testing the per-book readiness a run's page states";

    const auto book = [](const char* id,
                         std::int64_t booked,
                         std::int64_t valued,
                         std::vector<ores::reporting::messaging::report_unvalued_trade> lost) {
        ores::reporting::messaging::report_book_trade_readiness row;
        row.book_id = id;
        row.booked = booked;
        row.valued = valued;
        row.not_valued = booked - valued;
        row.unvalued = std::move(lost);
        return row;
    };
    const auto lost =
        [](const char* trade,
           std::vector<ores::reporting::messaging::report_unvalued_address> addresses) {
            ores::reporting::messaging::report_unvalued_trade row;
            row.trade_id = trade;
            row.addresses = std::move(addresses);
            return row;
        };
    const auto stopped_by = [](const char* uri, const char* cause) {
        ores::reporting::messaging::report_unvalued_address row;
        row.oresmd_uri = uri;
        row.gap_cause = cause;
        return row;
    };

    const auto named = "00000000-0000-0000-0000-0000000000b1";
    const auto unnamed = "00000000-0000-0000-0000-0000000000b2";
    ores::refdata::domain::book flow;
    flow.id = boost::uuids::string_generator()(named);
    flow.name = "EMEA Rates Flow";
    const auto answer =
        run_routes::books_json({book(named,
                                     3,
                                     1,
                                     {lost("00000000-0000-0000-0000-0000000000c1",
                                           {stopped_by("Yield/USD/USD1D", "no point at the as-of"),
                                            stopped_by("FX/EUR/USD", "no series")})}),
                                book(unnamed, 2, 2, {})},
                               run_routes::names_of({flow}));

    // The book a name could be read for is named, and the book whose name could
    // not be read keeps its id rather than being left out.
    CHECK(answer.find(R"("book_name":"EMEA Rates Flow")") != std::string::npos);
    CHECK(answer.find(R"("book_name":"")") != std::string::npos);
    CHECK(answer.find(unnamed) != std::string::npos);

    // The counts are the rows copied, so a book that lost nothing states its
    // figures and no trade beside them. All three are pinned: a mapping that
    // drops or swaps one of them still satisfies a test of the other two.
    CHECK(answer.find(R"("booked":3)") != std::string::npos);
    CHECK(answer.find(R"("valued":1)") != std::string::npos);
    CHECK(answer.find(R"("not_valued":2)") != std::string::npos);
    CHECK(answer.find(R"("unvalued":[])") != std::string::npos);

    // The envelope is part of the answer both servers state, so it is pinned with
    // the rows rather than added by the route around them.
    CHECK(answer.starts_with(R"({"books":[)"));
    CHECK(answer.ends_with("]}"));

    // A trade states every address that stopped it, so the reason is whole and
    // not the first of it.
    CHECK(answer.find(R"("oresmd_uri":"Yield/USD/USD1D")") != std::string::npos);
    CHECK(answer.find(R"("gap_cause":"no point at the as-of")") != std::string::npos);
    CHECK(answer.find(R"("oresmd_uri":"FX/EUR/USD")") != std::string::npos);
    CHECK(answer.find(R"("gap_cause":"no series")") != std::string::npos);

    // A name read that is refused states no book: the names are empty and the
    // counts stand exactly as the run stated them, so a member who may read the
    // run but not the books still sees what the run lost.
    const auto refused = run_routes::books_json({book(named, 3, 1, {})}, run_routes::names_of({}));
    CHECK(refused.find(R"("book_name":"")") != std::string::npos);
    CHECK(refused.find(R"("booked":3)") != std::string::npos);
    CHECK(refused.find(R"("valued":1)") != std::string::npos);
    CHECK(refused.find(named) != std::string::npos);
}
