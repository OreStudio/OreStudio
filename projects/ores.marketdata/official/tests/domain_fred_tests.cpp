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
#include "ores.marketdata.official/domain/fred.hpp"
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

/// The first lines of the ten year series as the Fed sent them on 2026-12-03, with the holiday
/// of 26 November as the Fed states it.
const std::string fred_dgs10_file = "observation_date,DGS10\n"
                                    "2026-12-01,5.06\n"
                                    "2026-11-30,4.93\n"
                                    "2026-11-27,5.05\n";

/// A series whose answer is the header alone, which is a window the Fed holds no day of.
const std::string fred_empty_series = "observation_date,DGS1MO\n";

/// A transport that gives its stored answers in order, and records each address asked.
class fred_transport final : public net::transport {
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

constexpr year_month_day fred_day(int y, int m, int d) {
    return year_month_day{year{y}, month{static_cast<unsigned>(m)}, day{static_cast<unsigned>(d)}};
}

const published_fixing* find_fred(const std::vector<published_fixing>& fixings,
                                  year_month_day date,
                                  std::string_view series) {
    const auto it = std::ranges::find_if(
        fixings, [&](const auto& f) { return f.date == date && f.external_id == series; });
    return it == fixings.end() ? nullptr : &*it;
}

}

TEST_CASE("a_series_reads_each_day_as_a_decimal_fixing", "[domain][fred]") {
    const auto fixings = parse_fred_cmt(fred_dgs10_file, "DGS10");

    REQUIRE(fixings.has_value());
    REQUIRE(fixings->size() == 3);
    const auto* ten = find_fred(*fixings, fred_day(2026, 12, 1), "DGS10");
    REQUIRE(ten != nullptr);
    CHECK(ten->value == "0.0506");
    const auto* previous = find_fred(*fixings, fred_day(2026, 11, 30), "DGS10");
    REQUIRE(previous != nullptr);
    CHECK(previous->value == "0.0493");
}

TEST_CASE("a_series_with_no_day_in_the_window_reads_as_no_fixing", "[domain][fred]") {
    const auto fixings = parse_fred_cmt(fred_empty_series, "DGS1MO");

    REQUIRE(fixings.has_value());
    CHECK(fixings->empty());
}

TEST_CASE("a_day_the_series_does_not_state_holds_no_fixing", "[domain][fred]") {
    const std::string with_gaps = "observation_date,DGS10\n"
                                  "2026-11-27,5.05\n"
                                  "2026-11-26,\n"
                                  "2026-11-25,.\n";

    const auto fixings = parse_fred_cmt(with_gaps, "DGS10");

    REQUIRE(fixings.has_value());
    REQUIRE(fixings->size() == 1);
    CHECK(fixings->front().date == fred_day(2026, 11, 27));
}

TEST_CASE("a_series_the_fed_writes_another_way_is_an_error_and_not_a_fixing", "[domain][fred]") {
    CHECK_FALSE(parse_fred_cmt("<html>Not found</html>", "DGS10").has_value());
    CHECK_FALSE(parse_fred_cmt("date,DGS10\n2026-12-01,5.06\n", "DGS10").has_value());
    CHECK_FALSE(parse_fred_cmt("observation_date,DGS30\n2026-12-01,5.06\n", "DGS10").has_value());
    CHECK_FALSE(parse_fred_cmt("observation_date,DGS10\n2026-12-01\n", "DGS10").has_value());
    CHECK_FALSE(parse_fred_cmt("observation_date,DGS10\n12/01/2026,5.06\n", "DGS10").has_value());
    CHECK_FALSE(parse_fred_cmt("observation_date,DGS10\n2026-12-01,5.0x\n", "DGS10").has_value());
}

TEST_CASE("the_fred_fetcher_serves_the_series_of_the_curve", "[domain][fred]") {
    fred_transport transport;
    fred_cmt_fetcher fetcher(transport, "https://fred.stlouisfed.org");

    const auto series = fetcher.universe("CMT");
    REQUIRE(series.has_value());
    CHECK(series->size() == 11);
    CHECK(series->front() == "DGS1MO");
    CHECK(series->back() == "DGS30");
    CHECK_FALSE(fetcher.universe("PAR_YIELD").has_value());
    CHECK(transport.asked.empty());
}

TEST_CASE("a_window_asks_the_curve_one_series_at_a_time", "[domain][fred]") {
    fred_transport transport;
    // One answer a series, in the order the fetcher asks for them: the ten year series states
    // three days and the rest state none.
    for (const auto series : fred_cmt_series())
        transport.answers.push_back({200,
                                     "text/csv",
                                     series == "DGS10" ?
                                         fred_dgs10_file :
                                         "observation_date," + std::string(series) + "\n"});
    fred_cmt_fetcher fetcher(transport, "https://fred.stlouisfed.org/");

    const auto fixings = fetcher.fixings("CMT", fred_day(2026, 11, 30), fred_day(2026, 12, 3));

    // Only 1 December and 30 November fall in the window, so two days of the ten year series.
    REQUIRE(fixings.has_value());
    CHECK(fixings->size() == 2);
    REQUIRE(transport.asked.size() == 11);
    CHECK(transport.asked.front() == "https://fred.stlouisfed.org/graph/"
                                     "fredgraph.csv?id=DGS1MO&cosd=2026-11-30&coed=2026-12-03");
    CHECK(
        transport.asked.back() ==
        "https://fred.stlouisfed.org/graph/fredgraph.csv?id=DGS30&cosd=2026-11-30&coed=2026-12-03");
}

TEST_CASE("a_window_that_ends_before_it_starts_reads_nothing", "[domain][fred]") {
    fred_transport transport;
    fred_cmt_fetcher fetcher(transport, "https://fred.stlouisfed.org");

    const auto fixings = fetcher.fixings("CMT", fred_day(2026, 12, 3), fred_day(2026, 11, 30));

    REQUIRE(fixings.has_value());
    CHECK(fixings->empty());
    CHECK(transport.asked.empty());
}

TEST_CASE("a_series_the_fed_no_longer_states_fails_the_window", "[domain][fred]") {
    fred_transport transport;
    transport.answers.push_back({404, "text/html", "not found"});
    fred_cmt_fetcher fetcher(transport, "https://fred.stlouisfed.org");

    const auto fixings = fetcher.fixings("CMT", fred_day(2026, 11, 30), fred_day(2026, 12, 3));

    REQUIRE_FALSE(fixings.has_value());
    CHECK(fixings.error().contains("DGS1MO"));
}

TEST_CASE("a_series_the_fed_refuses_is_an_error", "[domain][fred]") {
    fred_transport transport;
    transport.answers.push_back({500, "text/html", "Server Error"});
    fred_cmt_fetcher fetcher(transport, "https://fred.stlouisfed.org");

    const auto fixings = fetcher.fixings("CMT", fred_day(2026, 11, 30), fred_day(2026, 12, 3));

    REQUIRE_FALSE(fixings.has_value());
    CHECK(fixings.error().contains("answered 500"));
}

TEST_CASE("a_key_that_is_not_the_curve_is_refused", "[domain][fred]") {
    fred_transport transport;
    fred_cmt_fetcher fetcher(transport, "https://fred.stlouisfed.org");

    const auto fixings =
        fetcher.fixings("PAR_YIELD", fred_day(2026, 11, 30), fred_day(2026, 12, 3));

    REQUIRE_FALSE(fixings.has_value());
    CHECK(fixings.error().contains("CMT"));
    CHECK(transport.asked.empty());
}

TEST_CASE("a_series_with_windows_line_ends_reads_the_same", "[domain][fred]") {
    const std::string crlf = "observation_date,DGS10\r\n"
                             "2026-12-01,5.06\r\n"
                             "\r\n";

    const auto fixings = parse_fred_cmt(crlf, "DGS10");

    REQUIRE(fixings.has_value());
    REQUIRE(fixings->size() == 1);
    CHECK(fixings->front().value == "0.0506");
}
