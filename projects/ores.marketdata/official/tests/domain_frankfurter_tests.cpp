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
#include "ores.marketdata.official/domain/frankfurter.hpp"
#include "ores.marketdata.official/domain/source_feed.hpp"
#include <catch2/catch_test_macros.hpp>
#include <map>
#include <stdexcept>
#include <string>
#include <utility>
#include <vector>

namespace {

using namespace ores::marketdata::official::domain;
using namespace std::chrono;
namespace net = ores::http::client::net;

/// Rows of =/v2/providers/ecb/rates= as Frankfurter sent them on 2026-10-28, cut short.
const std::string ecb_rates = R"([{"date":"2026-10-20","base":"EUR","quote":"AUD","rate":1.6056},)"
                              R"({"date":"2026-10-20","base":"EUR","quote":"EUR","rate":1.0},)"
                              R"({"date":"2026-10-20","base":"EUR","quote":"USD","rate":1.1612},)"
                              R"({"date":"2026-10-21","base":"EUR","quote":"USD","rate":1.1598},)"
                              R"({"date":"2026-10-21","base":"EUR","quote":"CZK","rate":24.329}])";

/// Entries of =/v2/providers= in the same shape, cut short.
const std::string providers =
    R"([{"key":"ECB","pivot_currency":"EUR","currencies":["AUD","EUR","USD","CZK"]},)"
    R"({"key":"BOE","pivot_currency":"GBP","currencies":["GBP","USD","EUR"]}])";

/// A transport that answers each address with a stored body, and records what it was asked.
class stored_transport final : public net::transport {
public:
    std::map<std::string, std::string> bodies;
    std::vector<std::string> asked;

    std::expected<net::response, net::failure> get(std::string_view url,
                                                   const net::request_limits&) override {
        asked.emplace_back(url);
        const auto found = bodies.find(std::string(url));
        if (found == bodies.end())
            return std::unexpected(net::failure{net::failure_kind::network, "no stored body"});
        return net::response{200, "application/json", found->second};
    }
};

/// A publisher in a notation of its own, so a source shows it is not tied to Frankfurter.
class series_fetcher final : public fetcher {
public:
    std::vector<published_fixing> published;
    /// The windows the source asked it for, in the order it asked.
    std::vector<std::pair<year_month_day, year_month_day>> asked;

    std::string_view adapter_code() const override {
        return "series";
    }
    std::string_view id_scheme() const override {
        return "series_code";
    }
    std::string_view field() const override {
        return "value";
    }
    std::expected<std::vector<std::string>, std::string> universe(std::string_view) override {
        return std::vector<std::string>{"RATE_ON"};
    }
    std::expected<std::vector<published_fixing>, std::string>
    fixings(std::string_view, year_month_day from, year_month_day to) override {
        asked.emplace_back(from, to);
        return published;
    }
};

constexpr year_month_day d(int day) {
    return year_month_day{year{2026}, month{10}, std::chrono::day{static_cast<unsigned>(day)}};
}

}

TEST_CASE("a_rates_response_reads_as_rates_without_the_pivot_against_itself",
          "[domain][frankfurter]") {
    const auto rates = parse_rates(ecb_rates);

    REQUIRE(rates.has_value());
    REQUIRE(rates->size() == 4);
    CHECK(rates->front().date == d(20));
    CHECK(rates->front().base == "EUR");
    CHECK(rates->front().quote == "AUD");
    CHECK(rates->front().rate == "1.6056");
    CHECK(rates->back().rate == "24.329");
}

TEST_CASE("a_provider_quotes_its_currencies_and_not_its_pivot", "[domain][frankfurter]") {
    const auto ecb = parse_universe(providers, "ecb");

    REQUIRE(ecb.has_value());
    CHECK(ecb->pivot == "EUR");
    CHECK(ecb->currencies == std::vector<std::string>{"AUD", "USD", "CZK"});
    CHECK_FALSE(parse_universe(providers, "fed").has_value());
}

TEST_CASE("a_response_that_is_not_a_list_of_rates_is_refused", "[domain][frankfurter]") {
    CHECK_FALSE(parse_rates("{}").has_value());
    CHECK_FALSE(parse_rates("not json").has_value());
    CHECK_FALSE(parse_rates(R"([{"date":"2026-10-20","base":"EUR"}])").has_value());
    CHECK(parse_rates("[]").value().empty());
}

TEST_CASE("the_fixings_of_a_provider_wait_for_its_universe", "[domain][frankfurter]") {
    stored_transport transport;
    frankfurter_fetcher sut(transport, "https://x");

    const auto fixings = sut.fixings("ECB", d(20), d(21));

    CHECK_FALSE(fixings.has_value());
    CHECK(transport.asked.empty());
}

TEST_CASE("the_fetcher_asks_for_one_provider_and_never_the_blend", "[domain][frankfurter]") {
    stored_transport transport;
    transport.bodies["https://api.frankfurter.dev/v2/providers/ecb/"
                     "rates?from=2026-10-20&to=2026-10-21&base=EUR"] = ecb_rates;
    frankfurter_fetcher sut(transport, "https://api.frankfurter.dev/");

    const auto rates = sut.rates("ECB", "EUR", d(20), d(21));

    REQUIRE(rates.has_value());
    CHECK(rates->size() == 4);
    REQUIRE(transport.asked.size() == 1);
    CHECK(transport.asked.front().contains("/v2/providers/ecb/"));
}

TEST_CASE("a_source_sends_its_demanded_currencies_once_and_then_only_what_is_new",
          "[domain][source_feed]") {
    stored_transport transport;
    const std::string base = "https://api.frankfurter.dev";
    transport.bodies[base + "/v2/providers"] = providers;
    transport.bodies[base + "/v2/providers/ecb/rates?from=2026-10-19&to=2026-10-21&base=EUR"] =
        ecb_rates;
    transport.bodies[base + "/v2/providers/ecb/rates?from=2026-10-22&to=2026-10-22&base=EUR"] =
        R"([{"date":"2026-10-22","base":"EUR","quote":"USD","rate":1.1620}])";
    frankfurter_fetcher fetcher(transport, base);
    source_feed sut({"ecb-frankfurter", "ecb", "frankfurter", "ECB"}, fetcher, 2);
    REQUIRE(sut.load_universe().has_value());

    const auto answer = sut.demand({{{"iso4217", "USD", "rate"}, {"iso4217", "JPY", "rate"}}});
    CHECK(answer.accepted.size() == 1);
    REQUIRE(answer.rejected.size() == 1);
    CHECK(answer.rejected.front().id.external_id == "JPY");

    std::vector<ores::marketdata::messaging::adapter_tick> sent;
    const auto publish = [&](const ores::marketdata::messaging::adapter_tick& t) {
        sent.push_back(t);
    };
    REQUIRE(sut.refresh(d(21), publish).value() == 2);
    REQUIRE(sent.size() == 2);
    CHECK(sent[0].external_id == "USD");
    CHECK(sent[0].value == "1.1612");
    CHECK(sent[0].vendor_time == sys_days{d(20)} + hours(12));
    CHECK(sent[1].value == "1.1598");
    CHECK(sent[1].sequence > sent[0].sequence);

    CHECK(sut.refresh(d(22), publish).value() == 1);
    CHECK(sent.back().value == "1.162");
}

TEST_CASE("a_source_announces_its_universe_in_the_publishers_notation", "[domain][source_feed]") {
    stored_transport transport;
    transport.bodies["https://x/v2/providers"] = providers;
    frankfurter_fetcher fetcher(transport, "https://x");
    source_feed sut({"boe-frankfurter", "boe", "frankfurter", "BOE"}, fetcher, 30);
    REQUIRE(sut.load_universe().has_value());

    const auto announce = sut.announcement();

    CHECK(announce.adapter_id == "boe-frankfurter");
    CHECK(announce.provider_code == "boe");
    REQUIRE(announce.universe.size() == 2);
    CHECK(announce.universe.front().id_scheme == "iso4217");
    CHECK(announce.universe.front().field == "rate");
}

TEST_CASE("a_rate_against_another_base_than_the_pivot_is_refused", "[domain][source_feed]") {
    stored_transport transport;
    const std::string base = "https://x";
    transport.bodies[base + "/v2/providers"] = providers;
    transport.bodies[base + "/v2/providers/boe/rates?from=2026-10-20&to=2026-10-21&base=GBP"] =
        R"([{"date":"2026-10-20","base":"EUR","quote":"USD","rate":1.1612},)"
        R"({"date":"2026-10-21","base":"GBP","quote":"USD","rate":1.3389}])";
    frankfurter_fetcher fetcher(transport, base);
    source_feed sut({"boe-frankfurter", "boe", "frankfurter", "BOE"}, fetcher, 1);
    REQUIRE(sut.load_universe().has_value());
    sut.demand({{{"iso4217", "USD", "rate"}}});

    std::vector<ores::marketdata::messaging::adapter_tick> sent;
    const auto sent_count = sut.refresh(
        d(21), [&](const ores::marketdata::messaging::adapter_tick& t) { sent.push_back(t); });

    REQUIRE(sent_count.value() == 1);
    CHECK(sent.front().value == "1.3389");
    CHECK(fetcher.misbased() == 1);
}

TEST_CASE("a_demanded_currency_with_no_rates_reads_only_the_open_days_next_time",
          "[domain][source_feed]") {
    stored_transport transport;
    const std::string base = "https://x";
    const std::string others = R"([{"date":"2026-10-20","base":"EUR","quote":"USD","rate":1.1612},)"
                               R"({"date":"2026-10-21","base":"EUR","quote":"USD","rate":1.1598}])";
    transport.bodies[base + "/v2/providers"] = providers;
    transport.bodies[base + "/v2/providers/ecb/rates?from=2026-10-19&to=2026-10-21&base=EUR"] =
        others;
    transport.bodies[base + "/v2/providers/ecb/rates?from=2026-10-21&to=2026-10-22&base=EUR"] =
        others;
    frankfurter_fetcher fetcher(transport, base);
    source_feed sut({"ecb-frankfurter", "ecb", "frankfurter", "ECB"}, fetcher, 2);
    REQUIRE(sut.load_universe().has_value());
    sut.demand({{{"iso4217", "CZK", "rate"}}});
    const auto none = [](const ores::marketdata::messaging::adapter_tick&) {
    };

    REQUIRE(sut.refresh(d(21), none).value() == 0);
    REQUIRE(sut.refresh(d(22), none).value() == 0);

    REQUIRE(transport.asked.size() == 3);
    CHECK(transport.asked.back().contains("from=2026-10-21&to=2026-10-22"));
}

TEST_CASE("a_publish_that_fails_ends_the_refresh_and_the_next_sends_what_was_not_sent",
          "[domain][source_feed]") {
    stored_transport transport;
    const std::string base = "https://x";
    transport.bodies[base + "/v2/providers"] = providers;
    transport.bodies[base + "/v2/providers/ecb/rates?from=2026-10-19&to=2026-10-21&base=EUR"] =
        ecb_rates;
    transport.bodies[base + "/v2/providers/ecb/rates?from=2026-10-21&to=2026-10-21&base=EUR"] =
        ecb_rates;
    frankfurter_fetcher fetcher(transport, base);
    source_feed sut({"ecb-frankfurter", "ecb", "frankfurter", "ECB"}, fetcher, 2);
    REQUIRE(sut.load_universe().has_value());
    sut.demand({{{"iso4217", "USD", "rate"}}});

    int calls = 0;
    CHECK_THROWS(sut.refresh(d(21), [&](const ores::marketdata::messaging::adapter_tick&) {
        if (++calls == 2)
            throw std::runtime_error("lost connection");
    }));

    std::vector<std::string> resent;
    REQUIRE(sut.refresh(d(21),
                        [&](const ores::marketdata::messaging::adapter_tick& t) {
                            resent.push_back(t.value);
                        })
                .value() == 1);
    CHECK(resent == std::vector<std::string>{"1.1598"});
}

TEST_CASE("a_source_speaks_the_notation_of_its_fetcher", "[domain][source_feed]") {
    series_fetcher fetcher;
    fetcher.published = {{d(21), "RATE_ON", "3.62"}, {d(20), "RATE_ON", "3.61"}};
    source_feed sut({"on-series", "pub", "series", "PUB"}, fetcher, 5);
    REQUIRE(sut.load_universe().has_value());

    const auto announce = sut.announcement();
    REQUIRE(announce.universe.size() == 1);
    CHECK(announce.universe.front().id_scheme == "series_code");
    CHECK(announce.universe.front().external_id == "RATE_ON");
    CHECK(announce.universe.front().field == "value");

    const auto answer =
        sut.demand({{{"iso4217", "RATE_ON", "rate"}, {"series_code", "RATE_ON", "value"}}});
    CHECK(answer.accepted.size() == 1);
    CHECK(answer.rejected.size() == 1);

    std::vector<ores::marketdata::messaging::adapter_tick> sent;
    REQUIRE(
        sut.refresh(d(22),
                    [&](const ores::marketdata::messaging::adapter_tick& t) { sent.push_back(t); })
            .value() == 2);
    REQUIRE(sent.size() == 2);
    CHECK(sent[0].id_scheme == "series_code");
    CHECK(sent[0].field == "value");
    CHECK(sent[0].value == "3.61");
    CHECK(sent[1].value == "3.62");
}

TEST_CASE("a_store_held_through_the_horizon_starts_the_window_the_day_after_it",
          "[domain][source_feed]") {
    series_fetcher fetcher;
    source_feed sut({"ecb-series", "ecb", "series", "PUB"}, fetcher, 5);
    REQUIRE(sut.load_universe().has_value());
    ores::marketdata::messaging::adapter_demand_request request;
    request.ids = {{"series_code", "RATE_ON", "value"}};
    request.held_through = {{{"series_code", "RATE_ON", "value"}, d(21)}};
    sut.demand(request);
    const auto none = [](const ores::marketdata::messaging::adapter_tick&) {
    };

    sut.set_horizon(cache_horizon{"marketdata.public_history_ecb", d(21)});

    REQUIRE(sut.refresh(d(24), none).value() == 0);
    REQUIRE(fetcher.asked.size() == 1);
    CHECK(fetcher.asked.front().first == d(22));
    CHECK(fetcher.asked.front().second == d(24));

    // An answer that states nothing settles no day, so the next read asks for the same days
    // again: the publisher may state any of them later.
    REQUIRE(sut.refresh(d(26), none).value() == 0);
    REQUIRE(fetcher.asked.size() == 2);
    CHECK(fetcher.asked.back().first == d(22));
    CHECK(fetcher.asked.back().second == d(26));

    // Once it states a day, the days before that one are settled and the stated day stays open.
    fetcher.published = {{d(25), "RATE_ON", "3.62"}};
    REQUIRE(sut.refresh(d(27), none).value() == 1);
    REQUIRE(sut.refresh(d(28), none).value() == 0);
    CHECK(fetcher.asked.back().first == d(26));
    CHECK(fetcher.asked.back().second == d(28));
}

TEST_CASE("a_source_with_no_cache_horizon_starts_its_window_at_the_backfill",
          "[domain][source_feed]") {
    series_fetcher fetcher;
    source_feed sut({"ecb-series", "ecb", "series", "PUB"}, fetcher, 5);
    REQUIRE(sut.load_universe().has_value());
    sut.demand({{{"series_code", "RATE_ON", "value"}}});
    const auto none = [](const ores::marketdata::messaging::adapter_tick&) {
    };

    REQUIRE(sut.refresh(d(22), none).value() == 0);

    REQUIRE(fetcher.asked.size() == 1);
    CHECK(fetcher.asked.front().first == d(17));
    CHECK(fetcher.asked.front().second == d(22));
}

TEST_CASE("a_cache_horizon_ahead_of_today_is_refused_and_fetches_nothing",
          "[domain][source_feed]") {
    series_fetcher fetcher;
    fetcher.published = {{d(24), "RATE_ON", "3.62"}};
    source_feed sut({"ecb-series", "ecb", "series", "PUB"}, fetcher, 5);
    REQUIRE(sut.load_universe().has_value());
    sut.demand({{{"series_code", "RATE_ON", "value"}}});
    sut.set_horizon(cache_horizon{"marketdata.public_history_ecb", d(25)});

    std::vector<ores::marketdata::messaging::adapter_tick> sent;
    const auto refused =
        sut.refresh(d(24), [&](const ores::marketdata::messaging::adapter_tick& tick) {
            sent.push_back(tick);
        });

    REQUIRE_FALSE(refused.has_value());
    CHECK(refused.error() == "The cache horizon 2026-10-25 of dataset "
                             "'marketdata.public_history_ecb' is ahead of today, 2026-10-24, "
                             "so no window of 'ecb-series' is fetched");
    CHECK(fetcher.asked.empty());
    CHECK(sent.empty());
}

TEST_CASE("the_read_states_the_window_and_the_cache_horizon_it_used", "[domain][source_feed]") {
    series_fetcher fetcher;
    source_feed sut({"ecb-series", "ecb", "series", "PUB"}, fetcher, 5);
    REQUIRE(sut.load_universe().has_value());
    sut.demand({{{"series_code", "RATE_ON", "value"}}});

    sut.set_horizon(cache_horizon{"marketdata.public_history_ecb", d(21)});
    CHECK(sut.read_statement(d(22), d(24)) ==
          "Reading 'ecb-series', key PUB, from 2026-10-22 to 2026-10-24, for 1 id(s), after the "
          "cache horizon 2026-10-21 of marketdata.public_history_ecb");

    sut.set_horizon(std::nullopt);
    CHECK(sut.read_statement(d(17), d(22)) ==
          "Reading 'ecb-series', key PUB, from 2026-10-17 to 2026-10-22, for 1 id(s), with no "
          "cache horizon, so a backfill of 5 day(s)");
}

TEST_CASE("a_source_names_its_cache_dataset_after_its_provider", "[domain][source_feed]") {
    series_fetcher fetcher;
    source_feed sut({"ecb-series", "ECB", "frankfurter", "PUB"}, fetcher, 5);

    REQUIRE(sut.cache_dataset().has_value());
    CHECK(*sut.cache_dataset() == "marketdata.public_history_ecb");
}

TEST_CASE("a_source_of_a_cached_publisher_that_the_cache_holds_no_history_of_has_none",
          "[domain][source_feed]") {
    // The ECB's ESTR series carries the code of the cached FX source, so its publisher alone
    // would name the FX cache and hide the years the cache does not hold.
    series_fetcher fetcher;
    source_feed sut({"ecb-estr", "ecb", "ecb_portal", "EST.B.EU000A2X2A25.WT"}, fetcher, 5);
    CHECK_FALSE(sut.cache_dataset().has_value());
}

TEST_CASE("a_source_the_cache_holds_reads_its_horizon_from_the_dataset_it_names",
          "[domain][source_feed]") {
    series_fetcher fetcher;
    source_feed sut({"boc-fx", "boc", "boc_valet_fx", "FXEURCAD"}, fetcher, 5);
    REQUIRE(sut.cache_dataset().has_value());
    CHECK(*sut.cache_dataset() == "marketdata.public_history_boc");
}
