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
#include "ores.marketdata.official/domain/treasury.hpp"
#include <algorithm>
#include <catch2/catch_test_macros.hpp>
#include <deque>
#include <string>
#include <utility>
#include <vector>

namespace {

using namespace ores::marketdata::official::domain;
using namespace std::chrono;
namespace net = ores::http::client::net;

/// The first lines of the 2026 file as the Treasury sent it on 2026-11-30.
const std::string treasury_file_2026 =
    "Date,\"1 Mo\",\"1.5 Month\",\"2 Mo\",\"3 Mo\",\"4 Mo\",\"6 Mo\",\"1 Yr\",\"2 Yr\",\"3 Yr\","
    "\"5 Yr\",\"7 Yr\",\"10 Yr\",\"20 Yr\",\"30 Yr\"\n"
    "11/27/2026,4.27,4.28,4.30,4.35,4.38,4.46,4.61,4.69,4.72,4.74,4.82,4.94,5.36,5.33\n"
    "11/25/2026,4.27,4.27,4.30,4.34,4.37,4.44,4.56,4.61,4.64,4.65,4.74,4.85,5.28,5.24\n";

/// The last line of the 2016 file, when the curve had no 2 month and no 4 month term.
const std::string treasury_file_2016 =
    "Date,\"1 Mo\",\"3 Mo\",\"6 Mo\",\"1 Yr\",\"2 Yr\",\"3 Yr\",\"5 Yr\","
    "\"7 Yr\",\"10 Yr\",\"20 Yr\",\"30 Yr\"\n"
    "12/30/2016,0.44,0.51,0.62,0.85,1.20,1.47,1.93,2.25,2.45,2.79,3.06\n";

/// A day the Treasury left a term empty.
const std::string treasury_file_with_a_gap = "Date,\"1 Mo\",\"10 Yr\"\n"
                                             "10/14/2026,,4.10\n";

/// A transport that gives its stored answers in order, and records each address asked.
class treasury_transport final : public net::transport {
public:
    std::deque<net::response> answers;
    std::vector<std::string> asked;

    std::expected<net::response, net::failure> get(std::string_view url,
                                                   const net::request_limits&) override {
        asked.emplace_back(url);
        if (answers.empty())
            return std::unexpected(net::failure{net::failure_kind::network, "no stored answer"});
        auto answer = std::move(answers.front());
        answers.pop_front();
        return answer;
    }
};

constexpr year_month_day treasury_day(int y, int m, int d) {
    return year_month_day{year{y}, month{static_cast<unsigned>(m)}, day{static_cast<unsigned>(d)}};
}

const published_fixing*
find(const std::vector<published_fixing>& fixings, year_month_day date, std::string_view term) {
    const auto it = std::ranges::find_if(
        fixings, [&](const auto& f) { return f.date == date && f.external_id == term; });
    return it == fixings.end() ? nullptr : &*it;
}

}

TEST_CASE("a_yearly_par_yield_file_reads_each_term_as_a_decimal_fixing", "[domain][treasury]") {
    const auto fixings = parse_treasury_par_yields(treasury_file_2026);

    REQUIRE(fixings.has_value());
    // Two days of the thirteen terms the platform names; the 1.5 month term is not one.
    CHECK(fixings->size() == 26);
    const auto* ten = find(*fixings, treasury_day(2026, 11, 27), "10Y");
    REQUIRE(ten != nullptr);
    CHECK(ten->value == "0.0494");
    const auto* month = find(*fixings, treasury_day(2026, 11, 25), "1M");
    REQUIRE(month != nullptr);
    CHECK(month->value == "0.0427");
    CHECK(find(*fixings, treasury_day(2026, 11, 27), "30Y")->value == "0.0533");
}

TEST_CASE("a_year_without_a_term_reads_the_terms_it_has", "[domain][treasury]") {
    const auto fixings = parse_treasury_par_yields(treasury_file_2016);

    REQUIRE(fixings.has_value());
    CHECK(fixings->size() == 11);
    CHECK(find(*fixings, treasury_day(2016, 12, 30), "2M") == nullptr);
    CHECK(find(*fixings, treasury_day(2016, 12, 30), "10Y")->value == "0.0245");
}

TEST_CASE("an_empty_term_reads_as_no_fixing", "[domain][treasury]") {
    const auto fixings = parse_treasury_par_yields(treasury_file_with_a_gap);

    REQUIRE(fixings.has_value());
    REQUIRE(fixings->size() == 1);
    CHECK(fixings->front().external_id == "10Y");
}

TEST_CASE("a_malformed_par_yield_file_is_an_error_and_not_a_fixing", "[domain][treasury]") {
    CHECK_FALSE(parse_treasury_par_yields("<html>Not found</html>").has_value());
    CHECK_FALSE(parse_treasury_par_yields("Date,\"10 Yr\"\n2026-11-27,4.94\n").has_value());
    CHECK_FALSE(parse_treasury_par_yields("Date,\"10 Yr\"\n11/27/2026,n/a\n").has_value());
    CHECK_FALSE(parse_treasury_par_yields("Date,\"10 Yr\"\n11/27/2026\n").has_value());
}

TEST_CASE("the_treasury_fetcher_serves_the_par_yield_terms", "[domain][treasury]") {
    treasury_transport transport;
    treasury_fetcher fetcher(transport, "https://home.treasury.gov");

    const auto terms = fetcher.universe("PAR_YIELD");
    REQUIRE(terms.has_value());
    CHECK(terms->size() == 13);
    CHECK(terms->front() == "1M");
    CHECK(terms->back() == "30Y");
    CHECK_FALSE(fetcher.universe("REAL_YIELD").has_value());
    CHECK(transport.asked.empty());
}

TEST_CASE("a_window_reads_the_file_of_its_year_and_keeps_its_days", "[domain][treasury]") {
    treasury_transport transport;
    transport.answers.push_back({200, "text/csv", treasury_file_2026});
    treasury_fetcher fetcher(transport, "https://home.treasury.gov/");

    const auto fixings =
        fetcher.fixings("PAR_YIELD", treasury_day(2026, 11, 26), treasury_day(2026, 11, 30));

    // Only 27 November falls in the window, so one day of thirteen terms is kept.
    REQUIRE(fixings.has_value());
    CHECK(fixings->size() == 13);
    REQUIRE(transport.asked.size() == 1);
    CHECK(transport.asked.front() ==
          "https://home.treasury.gov/resource-center/data-chart-center/interest-rates/"
          "daily-treasury-rates.csv/2026/all?type=daily_treasury_yield_curve&"
          "field_tdr_date_value=2026&page&_format=csv");
}

TEST_CASE("a_par_yield_file_with_windows_line_ends_reads_the_same", "[domain][treasury]") {
    const std::string crlf = "Date,\"1 Mo\",\"10 Yr\"\r\n"
                             "11/27/2026,4.27,4.94\r\n"
                             "\r\n";

    const auto fixings = parse_treasury_par_yields(crlf);

    REQUIRE(fixings.has_value());
    REQUIRE(fixings->size() == 2);
    CHECK(find(*fixings, treasury_day(2026, 11, 27), "10Y")->value == "0.0494");
}

TEST_CASE("a_window_that_ends_before_it_starts_reads_nothing", "[domain][treasury]") {
    treasury_transport transport;
    treasury_fetcher fetcher(transport, "https://home.treasury.gov");

    const auto fixings =
        fetcher.fixings("PAR_YIELD", treasury_day(2026, 11, 30), treasury_day(2025, 11, 30));

    REQUIRE(fixings.has_value());
    CHECK(fixings->empty());
    CHECK(transport.asked.empty());
}

TEST_CASE("a_window_that_reaches_before_the_archive_keeps_the_years_it_holds",
          "[domain][treasury]") {
    treasury_transport transport;
    // The window starts a year the Treasury holds no file for, and the year after it does.
    transport.answers.push_back({404, "text/html", "not found"});
    transport.answers.push_back({200, "text/csv", treasury_file_2026});
    treasury_fetcher fetcher(transport, "https://home.treasury.gov");

    const auto fixings =
        fetcher.fixings("PAR_YIELD", treasury_day(2025, 12, 1), treasury_day(2026, 11, 30));

    // A year the publisher does not hold costs nothing: the year it does hold is read.
    REQUIRE(fixings.has_value());
    CHECK(fixings->size() == 26);
    REQUIRE(transport.asked.size() == 2);
    CHECK(transport.asked.front().find("/2025/") != std::string::npos);
    CHECK(transport.asked.back().find("/2026/") != std::string::npos);
}

TEST_CASE("a_yearly_file_the_publisher_refuses_is_an_error", "[domain][treasury]") {
    treasury_transport transport;
    transport.answers.push_back({500, "text/html", "Server Error"});
    treasury_fetcher fetcher(transport, "https://home.treasury.gov");

    // Only a 404 states a year with no file. An error is an error, and the window fails.
    const auto fixings =
        fetcher.fixings("PAR_YIELD", treasury_day(2026, 11, 26), treasury_day(2026, 11, 30));
    CHECK_FALSE(fixings.has_value());
    CHECK(fixings.error().find("answered 500") != std::string::npos);
}

TEST_CASE("a_window_whose_every_year_is_missing_is_an_error", "[domain][treasury]") {
    treasury_transport transport;
    transport.answers.push_back({404, "text/html", "not found"});
    treasury_fetcher fetcher(transport, "https://home.treasury.gov");

    // The publisher holds no file for any year of the window, which is not a quiet window: it
    // fails, so the source waits and asks for the same window again.
    const auto fixings =
        fetcher.fixings("PAR_YIELD", treasury_day(2026, 11, 26), treasury_day(2026, 11, 30));
    REQUIRE_FALSE(fixings.has_value());
    CHECK(fixings.error().find("held no par yield file for any of the 1 year(s)") !=
          std::string::npos);
}

TEST_CASE("the_format_is_a_setting_and_a_format_this_build_cannot_read_is_refused",
          "[domain][treasury]") {
    treasury_transport transport;
    transport.answers.push_back({200, "text/csv", treasury_file_2026});

    // The export is the shape this build reads, and it is what a source gets by default.
    treasury_fetcher csv(transport, "https://home.treasury.gov");
    const auto fixings =
        csv.fixings("PAR_YIELD", treasury_day(2026, 11, 26), treasury_day(2026, 11, 30));
    CHECK(fixings.has_value());
    CHECK(transport.asked.size() == 1);

    // The publisher's next shape is a setting, and a setting this build has no reader for is
    // refused by name rather than read as if it were the export.
    treasury_fetcher api(transport, "https://home.treasury.gov", "api");
    const auto refused =
        api.fixings("PAR_YIELD", treasury_day(2026, 11, 26), treasury_day(2026, 11, 30));
    REQUIRE_FALSE(refused.has_value());
    CHECK(refused.error().find("'api'") != std::string::npos);
    CHECK(refused.error().find("csv") != std::string::npos);
    // No request went out for a shape it cannot read.
    CHECK(transport.asked.size() == 1);
}
