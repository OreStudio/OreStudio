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
 * FOR A PARTICULAR PURPOSE. See the GNU General Public License for more details.
 *
 * You should have received a copy of the GNU General Public License along with
 * this program; if not, write to the Free Software Foundation, Inc., 51
 * Franklin Street, Fifth Floor, Boston, MA 02110-1301, USA.
 *
 */
#include "ores.marketdata.api/datum/oresmd_uri_codec.hpp"
#include "ores.synthetic.api/feeds/derived_ir_vol.hpp"
#include "ores.synthetic.api/feeds/derived_ir_vol_feed.hpp"
#include <boost/uuid/uuid_io.hpp>
#include <algorithm>
#include <catch2/catch_approx.hpp>
#include <catch2/catch_test_macros.hpp>
#include <chrono>
#include <cstdint>
#include <expected>
#include <map>
#include <random>
#include <set>
#include <string>
#include <vector>

using namespace ores::synthetic::feed;

namespace {

using std::chrono::January;
using std::chrono::sys_days;

/// A rate that wanders from four percent, one observation a day, on a seed of its own.
std::vector<ores::analytics::quant::math::dated_level> ir_wandering_rate(int count,
                                                                         std::uint32_t seed) {
    std::mt19937 generator(seed);
    std::normal_distribution<double> step(0.0, 0.0002);
    std::vector<ores::analytics::quant::math::dated_level> out;
    out.reserve(static_cast<std::size_t>(count));
    double rate = 0.04;
    for (int i = 0; i < count; ++i) {
        rate = std::clamp(rate + step(generator), 0.005, 0.12);
        out.push_back({.date = std::chrono::year_month_day{sys_days{std::chrono::year{2026} /
                                                                    January / (i + 1)}},
                       .level = rate});
    }
    return out;
}

derived_ir_quote_id quote_at(const derived_ir_derivation& run,
                             const std::string& term,
                             const std::string& expiry,
                             const std::string& strike) {
    const auto found = std::ranges::find_if(run.quotes, [&](const derived_ir_quote& q) {
        return q.id.term == term && q.id.expiry == expiry && q.id.strike == strike;
    });
    REQUIRE(found != run.quotes.end());
    return found->id;
}

}

TEST_CASE("a derived interest rate quote names its currency, expiry, term and strike",
          "[derived_ir_vol]") {
    const derived_ir_quote_id id{.ccy = "USD", .expiry = "1Y", .term = "5Y", .strike = "ATM"};
    CHECK(derived_ir_external_id(id) == "USD/1Y/5Y/ATM");

    const auto parsed = parse_derived_ir_external_id(derived_ir_external_id(id));
    REQUIRE(parsed);
    CHECK(*parsed == id);

    // A decade of years is a tenor, and a wing is a level of the ladder.
    const derived_ir_quote_id wing{.ccy = "GBP", .expiry = "10Y", .term = "30Y", .strike = "-2"};
    CHECK(derived_ir_external_id(wing) == "GBP/10Y/30Y/-2");
    CHECK(parse_derived_ir_external_id("GBP/10Y/30Y/-2") == wing);
}

TEST_CASE("a vendor id outside the derived source's notation is refused", "[derived_ir_vol]") {
    // A strike the ladder does not quote, a label that is no tenor, and a field too few or too
    // many: each is refused by name rather than guessed at.
    CHECK_FALSE(parse_derived_ir_external_id("USD/1Y/5Y/50"));
    CHECK_FALSE(parse_derived_ir_external_id("USD/1Y/5Y/"));
    CHECK_FALSE(parse_derived_ir_external_id("USD/1Y/5Y"));
    CHECK_FALSE(parse_derived_ir_external_id("USD/1Y/5Y/ATM/1"));
    CHECK_FALSE(parse_derived_ir_external_id("USD/SPOT/5Y/ATM"));
    CHECK_FALSE(parse_derived_ir_external_id("USD/1Y/SWAP/ATM"));
    CHECK_FALSE(parse_derived_ir_external_id(""));
    CHECK_FALSE(parse_derived_ir_external_id("/1Y/5Y/ATM"));
}

TEST_CASE("the strike axis is a distance from the money, stated by the label", "[derived_ir_vol]") {
    CHECK(*derived_ir_strike_distance("ATM") == 0.0);
    CHECK(*derived_ir_strike_distance("+1") == 1.0);
    CHECK(*derived_ir_strike_distance("-1") == -1.0);
    CHECK(*derived_ir_strike_distance("+2") == 2.0);
    CHECK(*derived_ir_strike_distance("-2") == -2.0);
    CHECK_FALSE(derived_ir_strike_distance("+3"));
    CHECK_FALSE(derived_ir_strike_distance(""));
}

TEST_CASE("an expiry ladder is ordered by length, and a label that is no tenor is left out",
          "[derived_ir_vol]") {
    const std::vector<std::string> labels{"10Y", "1Y", "3M", "BAD", "12M", ""};
    const auto ladder = derived_ir_expiry_ladder(labels);
    REQUIRE(ladder.size() == 4);
    // 12M and 1Y are one length, ordered by label.
    CHECK(ladder[0] == "3M");
    CHECK(ladder[1] == "12M");
    CHECK(ladder[2] == "1Y");
    CHECK(ladder[3] == "10Y");
}

TEST_CASE("a derived interest rate series states the method the kind table declares",
          "[derived_ir_vol]") {
    // The declaration is the class's, and the source keeps no copy of it: the code, the version
    // and the identifier are read through.
    CHECK(ir_vol_derivation().code == "IR_VOL_DERIVATION");
    CHECK(ir_vol_derivation().version == 1);
    CHECK(ir_vol_derivation().asset_class == "interest_rates");
    CHECK(ir_vol_derivation().transform ==
          ores::analytics::quant::math::volatility_transform::difference);

    // The identifier a stored series carries must not move, or the series it wrote become
    // unreadable as a statement of how they were made.
    CHECK(boost::uuids::to_string(derived_ir_method_id()) ==
          "2869a43f-2202-5b12-9e30-cfd8d5df3500");
}

TEST_CASE("a currency's series, and one quote in it, are the URIs the store reads",
          "[derived_ir_vol]") {
    // The datum grammar decides which fields identify a series and which name a point of one.
    // For a swaption only the currency identifies a series, so a currency's surface is one
    // series and its term, expiry and strike level are coordinates of its points.
    const auto series_uri = derived_ir_series_uri("USD");
    CHECK(series_uri == "oresmd://ir/USD?type=series&instrument=swaption&quote=rate_nvol");
    const auto quote_uri =
        derived_ir_quote_uri({.ccy = "USD", .expiry = "1Y", .term = "5Y", .strike = "ATM"});
    CHECK(quote_uri == "oresmd://ir/USD?type=quote&instrument=swaption&quote=rate_nvol"
                       "&expiry=1Y&term=5Y&dimension=ATM");
    // A wing states the standardised distance it was measured at, and the dimension says it is
    // one: a swaption's level is a number, and this source's number is a distance from the money.
    const auto wing_uri =
        derived_ir_quote_uri({.ccy = "USD", .expiry = "1Y", .term = "5Y", .strike = "-1"});
    CHECK(wing_uri == "oresmd://ir/USD?type=quote&instrument=swaption&quote=rate_nvol"
                      "&expiry=1Y&term=5Y&dimension=Smile&strike_level=-1");

    // The platform's own reader of a URI accepts both, which is what a series nothing can parse
    // would not be: the codec refuses a coordinate in a series, so a term must not be there.
    const auto series = ores::marketdata::datum::oresmd_uri_codec::read(series_uri);
    const std::string series_why = series.has_value() ? std::string{} : series.error();
    INFO(series_why);
    REQUIRE(series.has_value());
    CHECK(series->is_series());
    CHECK_FALSE(series->holds(ores::marketdata::datum::field::term));

    using ores::marketdata::datum::field;
    for (const auto& uri : {quote_uri, wing_uri}) {
        const auto quote = ores::marketdata::datum::oresmd_uri_codec::read(uri);
        const std::string quote_why = quote.has_value() ? std::string{} : quote.error();
        INFO(quote_why);
        REQUIRE(quote.has_value());
        CHECK_FALSE(quote->is_series());
        REQUIRE(quote->get<field::term>() != nullptr);
        CHECK(quote->get<field::term>()->text() == "5Y");
        REQUIRE(quote->get<field::expiry>() != nullptr);
        CHECK(quote->get<field::expiry>()->text() == "1Y");
    }
    const auto money = ores::marketdata::datum::oresmd_uri_codec::read(quote_uri);
    REQUIRE(money);
    // The money states a dimension and no level; only a wing states a level.
    REQUIRE(money->get<field::dimension>() != nullptr);
    CHECK(money->get<field::dimension>()->text() == "ATM");
    CHECK(money->get<field::strike_level>() == nullptr);
    const auto wing = ores::marketdata::datum::oresmd_uri_codec::read(wing_uri);
    REQUIRE(wing);
    REQUIRE(wing->get<field::strike_level>() != nullptr);
}

TEST_CASE("a currency's terms give a surface over the ladder at the newest day",
          "[derived_ir_vol]") {
    const auto two_year = ir_wandering_rate(400, 1);
    const auto five_year = ir_wandering_rate(400, 2);
    const std::vector<std::string> expiries{"1Y", "3M"};
    const std::vector<derived_ir_history> histories{{.term = "2Y", .levels = two_year},
                                                    {.term = "5Y", .levels = five_year}};

    const auto run = derive_ir_quotes(
        {.ccy = "USD",
         .histories = histories,
         .expiries = expiries,
         .model = {.model = ores::analytics::quant::math::short_rate_model::hull_white,
                   .mean_reversion = 0.05},
         .settings = {}});
    REQUIRE(run);
    CHECK(run->refusals.empty());
    // Two terms, two expiries and five strikes each: the surface the ladder states.
    CHECK(run->quotes.size() == 20);
    // The newest day the histories reach.
    CHECK(run->as_of == two_year.back().date);
    CHECK(run->method_version == 1);
    CHECK(run->method_id == derived_ir_method_id());

    // Every bank of the ladder is quoted, and the money is the ATM the derivation measured.
    CHECK(quote_at(*run, "2Y", "1Y", "ATM") ==
          derived_ir_quote_id{.ccy = "USD", .expiry = "1Y", .term = "2Y", .strike = "ATM"});
    for (const auto& quote : run->quotes) {
        INFO(derived_ir_external_id(quote.id));
        CHECK(quote.window > 0);
        CHECK(quote.level > 0.0);
        CHECK(quote.atm > 0.0);
        CHECK(quote.volatility > 0.0);
        if (quote.id.strike == "ATM")
            CHECK(quote.volatility == Catch::Approx(quote.atm).epsilon(1e-15));
    }
}

TEST_CASE("a term the run cannot derive is refused by name and the rest of the run stands",
          "[derived_ir_vol]") {
    const auto good = ir_wandering_rate(400, 3);
    const std::vector<std::string> expiries{"3M"};
    const std::vector<derived_ir_history> histories{
        {.term = "2Y", .levels = good},
        {.term = "5Y", .levels = {}},
        {.term = "SWAP", .levels = good},
    };

    const auto run = derive_ir_quotes(
        {.ccy = "GBP",
         .histories = histories,
         .expiries = expiries,
         .model = {.model = ores::analytics::quant::math::short_rate_model::hull_white,
                   .mean_reversion = 0.05},
         .settings = {}});
    REQUIRE(run);
    // Only the term with a history is quoted, and each refusal names what it lacked.
    CHECK(run->quotes.size() == 5);
    REQUIRE(run->refusals.size() == 2);
    CHECK(run->refusals[0] == "GBP: the term 5Y holds no history");
    CHECK(run->refusals[1] == "GBP: the term SWAP is not a tenor");
}

TEST_CASE("an expiry the sample does not cover is refused, and the shorter ones are quoted",
          "[derived_ir_vol]") {
    const auto short_history = ir_wandering_rate(100, 4);
    const std::vector<std::string> expiries{"1Y", "3M"};
    const std::vector<derived_ir_history> histories{{.term = "2Y", .levels = short_history}};

    const auto run = derive_ir_quotes(
        {.ccy = "USD",
         .histories = histories,
         .expiries = expiries,
         .model = {.model = ores::analytics::quant::math::short_rate_model::hull_white,
                   .mean_reversion = 0.05},
         .settings = {}});
    REQUIRE(run);
    CHECK(run->quotes.size() == 5);
    REQUIRE(run->refusals.size() == 1);
    CHECK(run->refusals.front().starts_with("USD 2Y 1Y: the pillar of 1 years needs 252"));
}

TEST_CASE("a run with nothing to derive says what it lacks", "[derived_ir_vol]") {
    const std::vector<std::string> expiries{"3M"};
    const std::vector<derived_ir_history> histories{{.term = "2Y", .levels = {}}};
    const auto empty_histories =
        derive_ir_quotes({.ccy = "USD", .histories = {}, .expiries = expiries, .settings = {}});
    REQUIRE_FALSE(empty_histories);
    CHECK(empty_histories.error() == "the currency USD holds no term history");

    // A currency whose only term holds no history is a run that says so and derives nothing.
    const auto nothing = derive_ir_quotes(
        {.ccy = "USD", .histories = histories, .expiries = expiries, .settings = {}});
    REQUIRE(nothing);
    CHECK(nothing->quotes.empty());
    CHECK(nothing->refusals.size() == 1);
    CHECK(nothing->refusals.front() == "USD: the term 2Y holds no history");
}

TEST_CASE("a term that stops short of the surface's day is refused, not quoted at that day",
          "[derived_ir_vol]") {
    // The two terms are read from histories of different lengths, as a store whose one vendor
    // published a term late holds them. A surface is one day's prices, so the short term is
    // named and the long one stands alone.
    const auto long_history = ir_wandering_rate(400, 11);
    auto short_history = ir_wandering_rate(300, 12);
    const std::vector<derived_ir_history> histories{{.term = "5Y", .levels = long_history},
                                                    {.term = "2Y", .levels = short_history}};
    const std::vector<std::string> expiries{"3M"};
    const auto run = derive_ir_quotes(
        {.ccy = "USD",
         .histories = histories,
         .expiries = expiries,
         .model = {.model = ores::analytics::quant::math::short_rate_model::hull_white,
                   .mean_reversion = 0.05},
         .settings = {}});
    REQUIRE(run);
    CHECK(run->as_of == long_history.back().date);
    REQUIRE(run->refusals.size() == 1);
    CHECK(run->refusals.front().starts_with("USD: the term 2Y reaches"));
    // Only the term that reaches the day is quoted, across the ladder's strikes.
    REQUIRE(run->quotes.size() == 5);
    for (const auto& quote : run->quotes)
        CHECK(quote.id.term == "5Y");
}

namespace {

/// A store that keeps what it is given, so a second run can be asked what it wrote.
///
/// It holds the points of a day, keyed by the quote each names, as the store's own upsert does:
/// writing a point a day already holds replaces it rather than counting it twice.
struct ir_fake_store final {
    std::map<std::string, std::map<std::chrono::year_month_day, std::set<std::string>>> held;
    std::vector<derived_ir_observation> written;
    std::size_t series_asked = 0;
    /// How many observations a write keeps before it fails, or zero for a write that keeps them
    /// all.
    std::size_t keep_before_failing = 0;

    derived_ir_store as_store() {
        return {.ensure_series =
                    [this](const std::string& ccy) {
                        ++series_asked;
                        return std::expected<std::string, std::string>(ccy);
                    },
                .points_held =
                    [this](const std::string& series_id,
                           const std::string&,
                           std::chrono::year_month_day day) {
                        return std::expected<std::size_t, std::string>(held[series_id][day].size());
                    },
                .write =
                    [this](const std::string& series_id,
                           const std::vector<derived_ir_observation>& observations) {
                        if (observations.empty())
                            return std::expected<void, std::string>{};
                        const auto keep = keep_before_failing == 0 ?
                                              observations.size() :
                                              std::min(keep_before_failing, observations.size());
                        for (std::size_t i = 0; i < keep; ++i) {
                            held[series_id][observations[i].day].insert(
                                derived_ir_external_id(observations[i].id));
                            written.push_back(observations[i]);
                        }
                        if (keep < observations.size())
                            return std::expected<void, std::string>(
                                std::unexpected("the connection dropped"));
                        return std::expected<void, std::string>{};
                    }};
    }
};

}

TEST_CASE("the source keeps a currency's surface once, and a second run writes nothing",
          "[derived_ir_vol][derived_ir_vol_feed]") {
    const auto two_year = ir_wandering_rate(400, 7);
    const auto five_year = ir_wandering_rate(400, 8);
    ir_fake_store store;
    std::vector<std::vector<ores::analytics::quant::math::dated_level>> held{two_year, five_year};

    derived_ir_vol_feed feed(
        "derived_ir_vol",
        "orestudio",
        {.terms =
             [&](const std::string& ccy) {
                 if (ccy != "USD")
                     return std::expected<std::vector<derived_ir_history>, std::string>(
                         std::unexpected("no history"));
                 return std::expected<std::vector<derived_ir_history>, std::string>(
                     std::vector<derived_ir_history>{{.term = "2Y", .levels = held[0]},
                                                     {.term = "5Y", .levels = held[1]}});
             }},
        {.model = ores::analytics::quant::math::short_rate_model::hull_white,
         .mean_reversion = 0.05},
        {},
        store.as_store());
    feed.set_universe({"USD", "GBP"}, {"3M"});

    // Two terms, one expiry and five strikes each: ten observations, and GBP is refused by name
    // because the store holds no history for it.
    CHECK(feed.persist() == 10);
    REQUIRE(feed.failures().size() == 1);
    CHECK(feed.failures().front() == "GBP: no history");
    CHECK(store.written.size() == 10);
    // One currency's surface is one series, however many terms and strikes it states. GBP is
    // refused before a series is asked for, so the store is asked once.
    CHECK(store.series_asked == 1);

    // The day is kept, so a second run over the same histories writes nothing and says the day
    // it states was already held, which is not the same answer as a run that had nothing to say.
    CHECK(feed.persist() == 0);
    CHECK(store.written.size() == 10);
    CHECK(feed.failures().size() == 1);
    CHECK(feed.days_already_held() == 1);
}

TEST_CASE("a day a failed write left part done is finished by the next run",
          "[derived_ir_vol][derived_ir_vol_feed]") {
    ir_fake_store store;
    // Six of the ten observations reach the store before the connection drops.
    store.keep_before_failing = 6;
    derived_ir_vol_feed feed(
        "derived_ir_vol",
        "orestudio",
        {.terms =
             [&](const std::string&) {
                 return std::expected<std::vector<derived_ir_history>, std::string>(
                     std::vector<derived_ir_history>{
                         {.term = "2Y", .levels = ir_wandering_rate(400, 7)},
                         {.term = "5Y", .levels = ir_wandering_rate(400, 8)}});
             }},
        {.model = ores::analytics::quant::math::short_rate_model::hull_white,
         .mean_reversion = 0.05},
        {},
        store.as_store());
    feed.set_universe({"USD"}, {"3M"});

    // The run says which currency it could not keep, and keeps nothing it did not write.
    CHECK(feed.persist() == 0);
    REQUIRE(feed.failures().size() == 1);
    CHECK(feed.failures().front().starts_with("USD: the connection dropped"));
    CHECK(store.written.size() == 6);

    // The day holds six of the ten points the run has, so it is not read as whole and the next
    // run completes it: it writes the observations again, and the store keeps the new versions.
    store.keep_before_failing = 0;
    CHECK(feed.persist() == 10);
    CHECK(feed.failures().empty());
    CHECK(store.written.size() == 16);

    // Now the day holds the ten points the run states, and a third run writes nothing.
    CHECK(feed.persist() == 0);
    CHECK(store.written.size() == 16);
    CHECK(feed.days_already_held() == 1);
}

TEST_CASE("a source with no store or no universe keeps nothing and says why",
          "[derived_ir_vol_feed]") {
    derived_ir_vol_feed feed(
        "derived_ir_vol",
        "orestudio",
        {.terms =
             [](const std::string&) {
                 return std::expected<std::vector<derived_ir_history>, std::string>(
                     std::vector<derived_ir_history>{});
             }},
        {});
    feed.set_universe({"USD"}, {"3M"});
    CHECK(feed.persist() == 0);
    REQUIRE(feed.failures().size() == 1);
    CHECK(feed.failures().front() ==
          "derived_ir_vol: the source holds no store, so it keeps nothing");
}
