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
#include "ores.marketdata.official/domain/source_feed.hpp"
#include <algorithm>
#include <array>
#include <catch2/catch_test_macros.hpp>
#include <deque>
#include <initializer_list>
#include <optional>
#include <string>
#include <utility>
#include <vector>

namespace {

using namespace ores::marketdata::official::domain;
using namespace std::chrono;
namespace net = ores::http::client::net;

/// The curve as the Fed sent it on 2026-12-06 for a window from 27 November: one column a
/// series, and no line for the holiday of 26 November.
const std::string fred_curve_file =
    "observation_date,DGS1MO,DGS3MO,DGS6MO,DGS1,DGS2,DGS3,DGS5,DGS7,DGS10,DGS20,DGS30\n"
    "2026-11-27,4.27,4.35,4.46,4.61,4.69,4.72,4.74,4.82,4.94,5.36,5.33\n"
    "2026-11-30,4.28,4.32,4.50,4.64,4.74,4.74,4.76,4.83,4.93,5.35,5.31\n"
    "2026-12-01,4.30,4.32,4.52,4.69,4.84,4.85,4.89,4.96,5.06,5.46,5.41\n";

/// The ten year series alone, the newest day first.
const std::string fred_dgs10_file = "observation_date,DGS10\n"
                                    "2026-12-01,5.06\n"
                                    "2026-11-30,4.93\n"
                                    "2026-11-27,5.05\n";

/// An answer whose header is all it holds, which is a window the Fed holds no day of.
const std::string fred_empty_series = "observation_date,DGS1MO\n";

constexpr std::array<std::string_view, 1> fred_ten{{"DGS10"}};
constexpr std::array<std::string_view, 1> fred_one_month{{"DGS1MO"}};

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

/// The key a test reads with; a real one is 32 lower case letters and digits.
const std::expected<std::string, std::string> fred_key{"abcdef0123456789abcdef0123456789"};

/// An answer of the FRED API for one series, as the API writes it: one object a day.
std::string fred_api_answer(std::initializer_list<std::pair<std::string, std::string>> days) {
    std::string out = R"({"realtime_start":"2026-12-19","units":"lin","observations":[)";
    bool first = true;
    for (const auto& [date, value] : days) {
        out += first ? "" : ",";
        first = false;
        out += R"({"realtime_start":"2026-12-19","realtime_end":"2026-12-19","date":")" + date +
               R"(","value":")" + value + R"("})";
    }
    return out + "]}";
}

/// The same days for every series of the curve, one API answer a series in tenor order.
void push_curve_answers(std::deque<net::response>& answers,
                        std::initializer_list<std::pair<std::string, std::string>> days) {
    for (std::size_t i = 0; i < fred_cmt_series().size(); ++i)
        answers.push_back({200, "application/json", fred_api_answer(days)});
}

}

TEST_CASE("a_series_reads_each_day_as_a_decimal_fixing", "[domain][fred]") {
    const auto fixings = parse_fred_cmt(fred_dgs10_file, fred_ten);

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
    const auto fixings = parse_fred_cmt(fred_empty_series, fred_one_month);

    REQUIRE(fixings.has_value());
    CHECK(fixings->empty());
}

TEST_CASE("a_day_the_series_does_not_state_holds_no_fixing", "[domain][fred]") {
    const std::string with_gaps = "observation_date,DGS10\n"
                                  "2026-11-27,5.05\n"
                                  "2026-11-26,\n"
                                  "2026-11-25,.\n";

    const auto fixings = parse_fred_cmt(with_gaps, fred_ten);

    REQUIRE(fixings.has_value());
    REQUIRE(fixings->size() == 1);
    CHECK(fixings->front().date == fred_day(2026, 11, 27));
}

TEST_CASE("a_series_the_fed_writes_another_way_is_an_error_and_not_a_fixing", "[domain][fred]") {
    CHECK_FALSE(parse_fred_cmt("<html>Not found</html>", fred_ten).has_value());
    CHECK_FALSE(parse_fred_cmt("date,DGS10\n2026-12-01,5.06\n", fred_ten).has_value());
    CHECK_FALSE(parse_fred_cmt("observation_date,DGS30\n2026-12-01,5.06\n", fred_ten).has_value());
    CHECK_FALSE(parse_fred_cmt("observation_date,DGS10\n2026-12-01\n", fred_ten).has_value());
    CHECK_FALSE(parse_fred_cmt("observation_date,DGS10\n12/01/2026,5.06\n", fred_ten).has_value());
    CHECK_FALSE(parse_fred_cmt("observation_date,DGS10\n2026-12-01,5.0x\n", fred_ten).has_value());
}

TEST_CASE("the_fred_fetcher_serves_the_series_of_the_curve", "[domain][fred]") {
    fred_transport transport;
    fred_cmt_fetcher fetcher(transport, "https://fred.stlouisfed.org", fred_key);

    const auto series = fetcher.universe("CMT");
    REQUIRE(series.has_value());
    CHECK(series->size() == 11);
    CHECK(series->front() == "DGS1MO");
    CHECK(series->back() == "DGS30");
    CHECK_FALSE(fetcher.universe("PAR_YIELD").has_value());
    CHECK(transport.asked.empty());
}

TEST_CASE("an_answer_of_the_curve_reads_every_series_it_names", "[domain][fred]") {
    const auto fixings = parse_fred_cmt(fred_curve_file, fred_cmt_series());

    REQUIRE(fixings.has_value());
    CHECK(fixings->size() == 33);
    const auto* month = find_fred(*fixings, fred_day(2026, 11, 27), "DGS1MO");
    REQUIRE(month != nullptr);
    CHECK(month->value == "0.0427");
    const auto* thirty = find_fred(*fixings, fred_day(2026, 12, 1), "DGS30");
    REQUIRE(thirty != nullptr);
    CHECK(thirty->value == "0.0541");
}

TEST_CASE("a_series_that_states_no_value_on_a_day_of_the_curve_holds_no_fixing", "[domain][fred]") {
    // The Fed states the one month rate from 2001 and the twenty year rate from 1993, so an
    // early day of the curve holds empty cells for them.
    const std::string early =
        "observation_date,DGS1MO,DGS3MO,DGS6MO,DGS1,DGS2,DGS3,DGS5,DGS7,DGS10,DGS20,DGS30\n"
        "1990-01-02,,7.83,7.89,7.81,7.87,7.90,7.87,7.98,7.94,,8.00\n";

    const auto fixings = parse_fred_cmt(early, fred_cmt_series());

    REQUIRE(fixings.has_value());
    CHECK(fixings->size() == 9);
    CHECK(find_fred(*fixings, fred_day(1990, 1, 2), "DGS1MO") == nullptr);
    CHECK(find_fred(*fixings, fred_day(1990, 1, 2), "DGS20") == nullptr);
}

TEST_CASE("an_answer_that_leaves_out_a_series_of_the_curve_is_an_error", "[domain][fred]") {
    const auto fixings = parse_fred_cmt(fred_dgs10_file, fred_cmt_series());

    REQUIRE_FALSE(fixings.has_value());
    CHECK(fixings.error().contains("DGS1MO"));
}

TEST_CASE("a_window_asks_each_series_of_the_curve_through_the_api", "[domain][fred]") {
    fred_transport transport;
    push_curve_answers(transport.answers, {{"2026-11-30", "4.93"}, {"2026-12-01", "5.06"}});
    fred_cmt_fetcher fetcher(transport, "https://api.stlouisfed.org/", fred_key);

    const auto fixings = fetcher.fixings("CMT", fred_day(2026, 11, 30), fred_day(2026, 12, 3));

    REQUIRE(fixings.has_value());
    CHECK(fixings->size() == 22);
    REQUIRE(transport.asked.size() == 11);
    CHECK(transport.asked.front() ==
          "https://api.stlouisfed.org/fred/series/observations?series_id=DGS1MO"
          "&observation_start=2026-11-30&observation_end=2026-12-03"
          "&file_type=json&api_key=abcdef0123456789abcdef0123456789");
    CHECK(transport.asked.back().contains("series_id=DGS30&"));
    const auto* ten = find_fred(*fixings, fred_day(2026, 12, 1), "DGS10");
    REQUIRE(ten != nullptr);
    CHECK(ten->value == "0.0506");
}

TEST_CASE("a_day_outside_the_window_is_not_kept", "[domain][fred]") {
    fred_transport transport;
    push_curve_answers(transport.answers, {{"2026-12-01", "5.06"}, {"2031-01-02", "4.00"}});
    fred_cmt_fetcher fetcher(transport, "https://api.stlouisfed.org", fred_key);

    const auto fixings = fetcher.fixings("CMT", fred_day(2026, 11, 27), fred_day(2026, 12, 3));

    REQUIRE(fixings.has_value());
    CHECK(fixings->size() == 11);
}

TEST_CASE("a_fetcher_without_a_key_refuses_the_window_and_asks_nothing", "[domain][fred]") {
    fred_transport transport;
    fred_cmt_fetcher fetcher(
        transport, "https://api.stlouisfed.org", std::unexpected("no publishers/fred_api_key"));

    const auto fixings = fetcher.fixings("CMT", fred_day(2026, 11, 30), fred_day(2026, 12, 3));

    REQUIRE_FALSE(fixings.has_value());
    CHECK(fixings.error().contains("needs a key"));
    CHECK(fixings.error().contains("publishers/fred_api_key"));
    CHECK(transport.asked.empty());
    CHECK(fetcher.universe("CMT").has_value());
}

TEST_CASE("a_refused_key_fails_the_window_and_is_not_written_out", "[domain][fred]") {
    fred_transport transport;
    transport.answers.push_back(
        {400,
         "application/json",
         R"({"error_code":400,"error_message":"Bad Request.  The value for variable api_key is not registered."})"});
    fred_cmt_fetcher fetcher(transport, "https://api.stlouisfed.org", fred_key);

    const auto fixings = fetcher.fixings("CMT", fred_day(2026, 11, 30), fred_day(2026, 12, 3));

    REQUIRE_FALSE(fixings.has_value());
    CHECK(fixings.error().contains("answered 400"));
    CHECK_FALSE(fixings.error().contains(*fred_key));
    CHECK(transport.asked.size() == 1);
}

TEST_CASE("an_api_answer_reads_each_day_as_a_decimal_fixing_of_its_series", "[domain][fred]") {
    const auto fixings = parse_fred_observations(
        fred_api_answer({{"2026-12-16", "4.90"}, {"2026-12-17", "."}, {"2026-12-18", "4.99"}}),
        "DGS10");

    REQUIRE(fixings.has_value());
    REQUIRE(fixings->size() == 2);
    CHECK(fixings->front().external_id == "DGS10");
    CHECK(fixings->front().value == "0.049");
    CHECK(fixings->back().date == fred_day(2026, 12, 18));
}

TEST_CASE("an_api_answer_that_is_not_a_series_is_an_error", "[domain][fred]") {
    CHECK_FALSE(parse_fred_observations("<html>Access Denied</html>", "DGS10").has_value());
    CHECK_FALSE(parse_fred_observations(R"({"error_code":400})", "DGS10").has_value());
    CHECK_FALSE(
        parse_fred_observations(R"({"observations":[{"date":"2026-12-17"}]})", "DGS10")
            .has_value());
}

TEST_CASE("a_cached_answer_of_the_curve_parses_as_a_live_one_does", "[domain][fred]") {
    fred_transport transport;
    fred_cmt_fetcher fetcher(transport, "https://fred.stlouisfed.org", fred_key);

    const auto fixings = fetcher.parse("CMT", fred_curve_file);

    REQUIRE(fixings.has_value());
    CHECK(fixings->size() == 33);
    CHECK_FALSE(fetcher.parse("PAR_YIELD", fred_curve_file).has_value());
    CHECK(transport.asked.empty());
}

TEST_CASE("a_window_that_ends_before_it_starts_reads_nothing", "[domain][fred]") {
    fred_transport transport;
    fred_cmt_fetcher fetcher(transport, "https://fred.stlouisfed.org", fred_key);

    const auto fixings = fetcher.fixings("CMT", fred_day(2026, 12, 3), fred_day(2026, 11, 30));

    REQUIRE(fixings.has_value());
    CHECK(fixings->empty());
    CHECK(transport.asked.empty());
}

TEST_CASE("a_series_the_api_no_longer_states_fails_the_window", "[domain][fred]") {
    fred_transport transport;
    transport.answers.push_back({200, "application/json", fred_api_answer({{"2026-12-01", "4.30"}})});
    transport.answers.push_back({404, "text/html", "not found"});
    fred_cmt_fetcher fetcher(transport, "https://api.stlouisfed.org", fred_key);

    const auto fixings = fetcher.fixings("CMT", fred_day(2026, 11, 30), fred_day(2026, 12, 3));

    REQUIRE_FALSE(fixings.has_value());
    CHECK(fixings.error().contains("answered 404"));
    CHECK(transport.asked.size() == 2);
}

TEST_CASE("a_series_the_fed_refuses_is_an_error", "[domain][fred]") {
    fred_transport transport;
    transport.answers.push_back({500, "text/html", "Server Error"});
    fred_cmt_fetcher fetcher(transport, "https://fred.stlouisfed.org", fred_key);

    const auto fixings = fetcher.fixings("CMT", fred_day(2026, 11, 30), fred_day(2026, 12, 3));

    REQUIRE_FALSE(fixings.has_value());
    CHECK(fixings.error().contains("answered 500"));
}

TEST_CASE("a_key_that_is_not_the_curve_is_refused", "[domain][fred]") {
    fred_transport transport;
    fred_cmt_fetcher fetcher(transport, "https://fred.stlouisfed.org", fred_key);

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

    const auto fixings = parse_fred_cmt(crlf, fred_ten);

    REQUIRE(fixings.has_value());
    REQUIRE(fixings->size() == 1);
    CHECK(fixings->front().value == "0.0506");
}

TEST_CASE("the_curves_source_names_the_cache_of_its_history", "[domain][fred]") {
    fred_transport transport;
    fred_cmt_fetcher fetcher(transport, "https://fred.stlouisfed.org", fred_key);
    source_feed sut({"ustreasury-par-yield", "ustreasury", "fred_cmt", "CMT"}, fetcher, 13515);

    CHECK(sut.cache_dataset() ==
          std::optional<std::string>{"marketdata.public_history_ustreasury"});
}

TEST_CASE("a_feed_replays_the_cached_curve_and_asks_the_fed_for_the_days_after_it",
          "[domain][fred]") {
    // The cache holds the curve through 30 November as the keyless CSV download answered it, and
    // the API states 1 December since, one answer a series.
    const std::string header =
        "observation_date,DGS1MO,DGS3MO,DGS6MO,DGS1,DGS2,DGS3,DGS5,DGS7,DGS10,DGS20,DGS30\n";
    const std::string cached =
        header + "2026-11-27,4.27,4.35,4.46,4.61,4.69,4.72,4.74,4.82,4.94,5.36,5.33\n"
                 "2026-11-30,4.28,4.32,4.50,4.64,4.74,4.74,4.76,4.83,4.93,5.35,5.31\n";
    fred_transport transport;
    for (const auto value : {"4.30", "4.32", "4.52", "4.69", "4.84", "4.85", "4.89", "4.96",
                             "5.06", "5.46", "5.41"})
        transport.answers.push_back(
            {200, "application/json", fred_api_answer({{"2026-12-01", value}})});
    fred_cmt_fetcher fetcher(transport, "https://fred.stlouisfed.org", fred_key);
    source_feed sut({"ustreasury-par-yield", "ustreasury", "fred_cmt", "CMT"}, fetcher, 13515);
    REQUIRE(sut.load_universe().has_value());
    sut.demand({{{"fred_cmt", "DGS10", "par_yield"}, {"fred_cmt", "DGS30", "par_yield"}}});
    sut.set_horizon(cache_horizon{"marketdata.public_history_ustreasury", fred_day(2026, 11, 30)});

    std::vector<std::string> sent;
    int cache_reads = 0;
    const auto count = sut.refresh(
        fred_day(2026, 12, 3),
        [&](const ores::marketdata::messaging::adapter_tick& t) { sent.push_back(t.value); },
        [&](year_month_day from,
            year_month_day) -> std::expected<std::optional<cached_answer>, std::string> {
            ++cache_reads;
            if (from > fred_day(2026, 11, 30))
                return std::optional<cached_answer>{};
            return cached_answer{cached, fred_day(2026, 11, 27), fred_day(2026, 11, 30)};
        });

    // Two days of two series from the cache, and one day of them from the Fed.
    REQUIRE(count.has_value());
    CHECK(*count == 6);
    CHECK(cache_reads == 1);
    CHECK(std::ranges::count(sent, "0.0494") == 1);
    CHECK(std::ranges::count(sent, "0.0541") == 1);
    REQUIRE(transport.asked.size() == 11);
    CHECK(transport.asked.front().contains("&observation_start=2026-12-01&"));
    CHECK(transport.asked.front().contains("&observation_end=2026-12-03&"));
}
