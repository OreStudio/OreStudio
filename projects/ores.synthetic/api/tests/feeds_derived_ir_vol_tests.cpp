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
#include "ores.analytics.quant/math/ir_vol_derivation.hpp"
#include "ores.analytics.quant/service/processes/vasicek_process.hpp"
#include "ores.marketdata.api/datum/oresmd_uri_codec.hpp"
#include "ores.synthetic.api/feeds/derived_ir_projection.hpp"
#include "ores.synthetic.api/feeds/derived_ir_vol.hpp"
#include "ores.synthetic.api/feeds/derived_ir_vol_feed.hpp"
#include <boost/uuid/uuid_io.hpp>
#include <algorithm>
#include <catch2/catch_approx.hpp>
#include <catch2/catch_test_macros.hpp>
#include <chrono>
#include <cmath>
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

namespace {

/// The Hull-White model at a mean reversion of 0.05, as a currency's curve might state it.
std::expected<ores::analytics::quant::math::short_rate_projection, std::string>
hull_white_at_005() {
    return ores::analytics::quant::math::short_rate_projection{
        .model = ores::analytics::quant::math::short_rate_model::hull_white,
        .mean_reversion = 0.05};
}

}

TEST_CASE("a_derived_interest_rate_quote_names_its_currency_expiry_term_and_strike",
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

TEST_CASE("a_vendor_id_outside_the_notation_is_refused", "[derived_ir_vol]") {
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

TEST_CASE("the_strike_axis_is_a_distance_from_the_money", "[derived_ir_vol]") {
    CHECK(*derived_ir_strike_distance("ATM") == 0.0);
    CHECK(*derived_ir_strike_distance("+1") == 1.0);
    CHECK(*derived_ir_strike_distance("-1") == -1.0);
    CHECK(*derived_ir_strike_distance("+2") == 2.0);
    CHECK(*derived_ir_strike_distance("-2") == -2.0);
    CHECK_FALSE(derived_ir_strike_distance("+3"));
    CHECK_FALSE(derived_ir_strike_distance(""));
}

TEST_CASE("an_expiry_ladder_is_ordered_by_length_and_drops_a_label_that_is_no_tenor",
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

TEST_CASE("a_derived_series_states_the_method_the_kind_table_declares", "[derived_ir_vol]") {
    // The declaration is the class's, and the source keeps no copy of it: the code, the version
    // and the identifier are read through.
    CHECK(ir_vol_derivation().code == "IR_VOL_DERIVATION");
    CHECK(ir_vol_derivation().version == 5);
    CHECK(ir_vol_derivation().asset_class == "interest_rates");
    CHECK(ir_vol_derivation().transform ==
          ores::analytics::quant::math::volatility_transform::difference);

    // The derivation lifts the projected level by its premium, so its values are risk-neutral
    // levels, and the premium that made them is the kind's.
    CHECK(ir_vol_derivation().probability_measure == "risk_neutral");
    CHECK(ir_vol_derivation().risk_premium > 0.0);

    // The identifier a stored series carries must not move, or the series it wrote become
    // unreadable as a statement of how they were made.
    CHECK(boost::uuids::to_string(derived_ir_method_id()) ==
          "2869a43f-2202-5b12-9e30-cfd8d5df3500");
}

TEST_CASE("a_currency_series_and_one_quote_in_it_are_the_uris_the_store_reads",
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

TEST_CASE("a_currency_terms_give_a_surface_over_the_ladder_at_the_newest_day", "[derived_ir_vol]") {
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
    CHECK(run->method_version == ir_vol_derivation().version);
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
        // The money is the projected ATM lifted by the kind's premium, and the risk-neutral ATM
        // the smile is placed on.
        CHECK(quote.implied_atm == Catch::Approx(quote.atm * (1.0 + quote.risk_premium)));
        CHECK(quote.risk_premium == ir_vol_derivation().risk_premium);
        if (quote.id.strike == "ATM")
            CHECK(quote.volatility == Catch::Approx(quote.implied_atm).epsilon(1e-15));
    }
}

TEST_CASE("a_cell_is_a_normal_sabr_smile_on_its_implied_atm_and_two_terms_differ",
          "[derived_ir_vol]") {
    const auto two_year = ir_wandering_rate(400, 1);
    const auto five_year = ir_wandering_rate(400, 2);
    const std::vector<std::string> expiries{"3M", "1Y"};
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
    REQUIRE(run->refusals.empty());

    const auto vol_at =
        [&](std::string_view term, std::string_view expiry, std::string_view strike) {
            const auto found = std::ranges::find_if(run->quotes, [&](const auto& q) {
                return q.id.term == term && q.id.expiry == expiry && q.id.strike == strike;
            });
            REQUIRE(found != run->quotes.end());
            return *found;
        };
    const auto shape = ores::analytics::quant::math::ir_smile_shape();
    for (const std::string_view term : {"2Y", "5Y"})
        for (const auto& level : derived_ir_strike_levels) {
            const auto q = vol_at(term, "1Y", level);
            CHECK(q.volatility ==
                  Catch::Approx(ores::analytics::quant::math::normal_sabr_vol(
                      q.implied_atm, 1.0, shape, *derived_ir_strike_distance(level))));
        }

    // Each term reads its own history, so one expiry's two terms differ in level, and the skew
    // the smile states is in units of each cell's own level, so they differ in skew too.
    const double atm_two = vol_at("2Y", "1Y", "ATM").volatility;
    const double atm_five = vol_at("5Y", "1Y", "ATM").volatility;
    CHECK(atm_two != Catch::Approx(atm_five));
    const double skew_two =
        vol_at("2Y", "1Y", "-1").volatility - vol_at("2Y", "1Y", "+1").volatility;
    const double skew_five =
        vol_at("5Y", "1Y", "-1").volatility - vol_at("5Y", "1Y", "+1").volatility;
    CHECK(skew_two > 0.0);
    CHECK(skew_two != Catch::Approx(skew_five));
}

TEST_CASE("a_run_measures_every_co_terminal_triple_its_cells_hold", "[derived_ir_vol]") {
    const std::vector<std::string> expiries{"5Y", "10Y"};
    const std::vector<derived_ir_history> histories{
        {.term = "5Y", .levels = ir_wandering_rate(4000, 1)},
        {.term = "10Y", .levels = ir_wandering_rate(4000, 2)}};
    const auto run = derive_ir_quotes(
        {.ccy = "USD",
         .histories = histories,
         .expiries = expiries,
         .model = {.model = ores::analytics::quant::math::short_rate_model::hull_white,
                   .mean_reversion = 0.05},
         .settings = {}});
    REQUIRE(run);
    // 5Y x 10Y spans 5Y x 5Y and 10Y x 5Y, and the ladder holds no other triple.
    REQUIRE(run->co_terminals.size() == 1);
    const auto& triple = run->co_terminals.front();
    CHECK(triple.expiry == "5Y");
    CHECK(triple.term == "10Y");
    CHECK(triple.first_term == "5Y");
    CHECK(triple.second_expiry == "10Y");
    CHECK(triple.second_term == "5Y");
    CHECK(triple.residual >= 0.0);
}

TEST_CASE("a_term_the_run_cannot_derive_is_refused_by_name_and_the_rest_stands",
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

TEST_CASE("an_expiry_the_sample_does_not_cover_is_refused_and_the_shorter_ones_are_quoted",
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

TEST_CASE("a_run_with_nothing_to_derive_says_what_it_lacks", "[derived_ir_vol]") {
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

TEST_CASE("a_term_that_stops_short_of_the_surface_day_is_refused", "[derived_ir_vol]") {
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
                    [this](const std::string& ccy, std::chrono::year_month_day day) {
                        return std::expected<std::size_t, std::string>(held[ccy][day].size());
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

TEST_CASE("the_source_keeps_a_currency_surface_once_and_a_second_run_writes_nothing",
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
             },
         .model =
             [](const std::string&) {
                 return hull_white_at_005();
             }},
        {},
        store.as_store());
    feed.set_universe({"USD/3M/2Y/ATM", "USD/3M/5Y/ATM", "GBP/3M/2Y/ATM"});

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

TEST_CASE("a_day_a_failed_write_left_part_done_is_finished_by_the_next_run",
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
             },
         .model =
             [](const std::string&) {
                 return hull_white_at_005();
             }},
        {},
        store.as_store());
    feed.set_universe({"USD/3M/2Y/ATM", "USD/3M/5Y/ATM"});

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

TEST_CASE("a_source_with_no_store_or_no_universe_keeps_nothing_and_says_why",
          "[derived_ir_vol_feed]") {
    derived_ir_vol_feed feed(
        "derived_ir_vol",
        "orestudio",
        {.terms =
             [](const std::string&) {
                 return std::expected<std::vector<derived_ir_history>, std::string>(
                     std::vector<derived_ir_history>{});
             },
         .model =
             [](const std::string&) {
                 return hull_white_at_005();
             }});
    feed.set_universe({"USD/3M/2Y/ATM", "USD/3M/5Y/ATM"});
    CHECK(feed.persist() == 0);
    REQUIRE(feed.failures().size() == 1);
    CHECK(feed.failures().front() ==
          "derived_ir_vol: the source holds no store, so it keeps nothing");
}

TEST_CASE("a_term_history_from_a_known_process_derives_its_closed_form_swaption",
          "[derived_ir_vol]") {
    // Thirty years of a Vasicek short rate, one business day a step, read as the 10Y zero yield:
    // the yield moves by sigma B(10) / 10, which the history holds, and the swaption on it at a
    // 10Y expiry carries that spread by the expiry's part of the projection alone.
    using ores::analytics::quant::math::short_rate_model;
    using ores::analytics::quant::math::short_rate_projection;
    const double kappa = 0.05;
    const double sigma = 0.009;
    ores::analytics::quant::service::vasicek_process process(
        kappa,
        0.04,
        sigma,
        0.04,
        ores::analytics::quant::math::rng_stream(ores::analytics::quant::math::stream_key{
            .run_seed = 3,
            .series = 9,
            .purpose = ores::analytics::quant::math::draw_purpose::market}),
        1.0 / 252.0);
    std::vector<ores::analytics::quant::math::dated_level> ten_year;
    for (auto day = sys_days{std::chrono::year{1996} / January / 2}; ten_year.size() < 30u * 252u;
         day += std::chrono::days{1}) {
        const std::chrono::weekday weekday{day};
        if (weekday == std::chrono::Saturday || weekday == std::chrono::Sunday)
            continue;
        process.next();
        ten_year.push_back({.date = std::chrono::year_month_day{day},
                            .level = -std::log(process.discount_factor(10 * 252)) / 10.0});
    }

    const short_rate_projection model{.model = short_rate_model::vasicek, .mean_reversion = kappa};
    const std::vector<std::string> expiries{"10Y"};
    const std::vector<derived_ir_history> histories{{.term = "10Y", .levels = ten_year}};
    const auto run = derive_ir_quotes({.ccy = "USD",
                                       .histories = histories,
                                       .expiries = expiries,
                                       .model = model,
                                       .settings = {}});
    REQUIRE(run);
    const auto atm = std::ranges::find_if(
        run->quotes, [](const auto& q) { return q.id.expiry == "10Y" && q.id.term == "10Y"; });
    REQUIRE(atm != run->quotes.end());

    const double closed_form = sigma * *ores::analytics::quant::math::projection_factor(
                                           {.expiry_years = 10.0, .term_years = 10.0}, model);
    CHECK(atm->atm == Catch::Approx(closed_form).epsilon(0.03));
    // The loading is applied once: carried by the whole factor again, the ATM would be lower by
    // the 10Y loading, about 21%.
    CHECK(atm->atm > closed_form * 0.9);
}

TEST_CASE("a_currency_whose_curve_states_no_model_is_refused_by_name", "[derived_ir_vol_feed]") {
    ir_fake_store store;
    derived_ir_vol_feed feed(
        "derived_ir_vol",
        "orestudio",
        {.terms =
             [](const std::string&) {
                 return std::expected<std::vector<derived_ir_history>, std::string>(
                     std::vector<derived_ir_history>{
                         {.term = "2Y", .levels = ir_wandering_rate(400, 7)}});
             },
         .model =
             [](const std::string&) {
                 return std::expected<ores::analytics::quant::math::short_rate_projection,
                                      std::string>(
                     std::unexpected("no curve that runs a process discounts USD"));
             }},
        {},
        store.as_store());
    feed.set_universe({"USD/3M/2Y/ATM", "USD/3M/5Y/ATM"});
    CHECK(feed.persist() == 0);
    CHECK(store.written.empty());
    REQUIRE_FALSE(feed.failures().empty());
    CHECK(std::ranges::any_of(feed.failures(), [](const auto& f) {
        return f == "USD: no curve that runs a process discounts USD";
    }));
}

TEST_CASE("a_curve_process_states_its_model_and_refuses_a_parameter_it_lacks_by_name",
          "[derived_ir_vol]") {
    using ores::analytics::quant::math::short_rate_model;
    const auto cir = short_rate_projection_of("COX_INGERSOLL_ROSS",
                                              {{"kappa", 0.01},
                                               {"theta", 0.04},
                                               {"sigma", 0.0502},
                                               {"initial_rate", 0.04},
                                               {"shift", 0.0082}});
    REQUIRE(cir);
    CHECK(cir->model == short_rate_model::cox_ingersoll_ross);
    CHECK(cir->mean_reversion == 0.01);
    CHECK(cir->sigma == 0.0502);
    CHECK(cir->shift == 0.0082);
    CHECK(cir->long_run_rate == 0.04);
    CHECK(cir->rate == 0.04);

    // A missing shift is none; a missing kappa or sigma is never read as zero.
    const auto unshifted = short_rate_projection_of(
        "COX_INGERSOLL_ROSS",
        {{"kappa", 0.01}, {"theta", 0.04}, {"sigma", 0.05}, {"initial_rate", 0.04}});
    REQUIRE(unshifted);
    CHECK(unshifted->shift == 0.0);
    const auto no_sigma = short_rate_projection_of(
        "COX_INGERSOLL_ROSS", {{"kappa", 0.01}, {"theta", 0.04}, {"initial_rate", 0.04}});
    REQUIRE_FALSE(no_sigma);
    CHECK(no_sigma.error() == "the process COX_INGERSOLL_ROSS states no sigma");
    const auto no_kappa = short_rate_projection_of("VASICEK", {{"theta", 0.04}, {"sigma", 0.01}});
    REQUIRE_FALSE(no_kappa);
    CHECK(no_kappa.error() == "the process VASICEK states no kappa");

    CHECK(short_rate_projection_of("HULL_WHITE", {{"kappa", 0.05}})->model ==
          short_rate_model::hull_white);
    CHECK(short_rate_projection_of("TWO_FACTOR_GAUSSIAN", {{"kappa_x", 0.05}})->mean_reversion ==
          0.05);
    CHECK_FALSE(short_rate_projection_of("A_PROCESS_NOBODY_NAMED", {{"kappa", 0.05}}));
}

TEST_CASE("a_term_that_stopped_publishing_is_read_from_after_its_last_break", "[derived_ir_vol]") {
    // Two years of a calm rate, four silent years, then two of a wandering one. Read whole, the
    // jump across the silence would be one day's move; read after the break, the term's spread
    // is the wandering rate's alone.
    std::vector<ores::analytics::quant::math::dated_level> broken;
    auto day = sys_days{std::chrono::year{2000} / January / 3};
    const auto add_business_days = [&](int count, double start, double step) {
        double level = start;
        for (int added = 0; added < count; day += std::chrono::days{1}) {
            const std::chrono::weekday weekday{day};
            if (weekday == std::chrono::Saturday || weekday == std::chrono::Sunday)
                continue;
            level += (added % 2 == 0 ? step : -step);
            broken.push_back({.date = std::chrono::year_month_day{day}, .level = level});
            ++added;
        }
    };
    add_business_days(504, 0.06, 0.0);
    day += std::chrono::days{4 * 365};
    add_business_days(504, 0.02, 0.0005);
    const auto after = std::vector(broken.end() - 504, broken.end());

    const std::vector<std::string> expiries{"1Y"};
    const ores::analytics::quant::math::short_rate_projection model{
        .model = ores::analytics::quant::math::short_rate_model::hull_white,
        .mean_reversion = 0.05};
    const auto whole = derive_ir_quotes(
        {.ccy = "USD",
         .histories = std::vector<derived_ir_history>{{.term = "30Y", .levels = broken}},
         .expiries = expiries,
         .model = model,
         .settings = {}});
    const auto clean = derive_ir_quotes(
        {.ccy = "USD",
         .histories = std::vector<derived_ir_history>{{.term = "30Y", .levels = after}},
         .expiries = expiries,
         .model = model,
         .settings = {}});
    REQUIRE(whole);
    REQUIRE(clean);
    REQUIRE_FALSE(whole->quotes.empty());
    REQUIRE(whole->quotes.size() == clean->quotes.size());
    for (std::size_t i = 0; i < whole->quotes.size(); ++i)
        CHECK(whole->quotes[i].atm == Catch::Approx(clean->quotes[i].atm).epsilon(1e-12));
}

TEST_CASE("a_currency_with_a_government_curve_reads_it_alone_and_waits_for_it",
          "[derived_ir_vol]") {
    const std::string treasury_10y =
        "oresmd://security/US-TREASURY?type=fixing&index=cmb&tenor=10Y";
    const std::string usd_swap_10y = "oresmd://ir/USD?type=fixing&index=swap&tenor=10Y";
    const std::string eur_swap_10y = "oresmd://ir/EUR?type=fixing&index=swap&tenor=10Y";
    const std::string eur_swap_2y = "oresmd://ir/EUR?type=fixing&index=swap&tenor=2Y";

    // With the Treasury held, USD reads it and never its swap rates; EUR, with no government
    // curve, reads its swap rates, and a series listed twice is read once.
    const std::vector<std::pair<std::string, std::string>> with_treasury{
        {treasury_10y, "ustreasury"},
        {usd_swap_10y, "ice"},
        {eur_swap_10y, "ice"},
        {eur_swap_10y, "ice"},
        {eur_swap_2y, "ice"}};
    const auto held = derived_ir_term_sources(with_treasury);
    CHECK(held.waiting.empty());
    REQUIRE(held.sources.size() == 3);
    CHECK(std::ranges::count_if(held.sources, [](const auto& s) { return s.ccy == "USD"; }) == 1);
    CHECK(std::ranges::find(held.sources, usd_swap_10y, &derived_ir_term_source::uri) ==
          held.sources.end());

    // While the Treasury is not held, USD waits rather than reading its simulated swap rates.
    const std::vector<std::pair<std::string, std::string>> loading{{usd_swap_10y, "ice"},
                                                                   {eur_swap_10y, "ice"}};
    const auto waits = derived_ir_term_sources(loading);
    REQUIRE(waits.waiting.size() == 1);
    CHECK(waits.waiting.front() == std::pair<std::string, std::string>{"USD", "US-TREASURY"});
    REQUIRE(waits.sources.size() == 1);
    CHECK(waits.sources.front().ccy == "EUR");
}

TEST_CASE("the_source_announces_the_catalogue_ids_it_writes_and_answers_demand_for_them",
          "[derived_ir_vol][derived_ir_vol_feed]") {
    derived_ir_vol_feed feed(
        "derived_ir_vol",
        "orestudio",
        {.terms =
             [](const std::string&) {
                 return std::expected<std::vector<derived_ir_history>, std::string>(
                     std::vector<derived_ir_history>{});
             },
         .model =
             [](const std::string&) {
                 return hull_white_at_005();
             }});
    // An id outside the source's notation is not one it serves, so it never enters the universe.
    feed.set_universe({"USD/1Y/5Y/ATM", "GBP/10Y/30Y/-2", "EURUSD/1Y/25RR"});

    const auto announced = feed.announcement();
    CHECK(announced.adapter_id == "derived_ir_vol");
    CHECK(announced.provider_code == "orestudio");
    REQUIRE(announced.universe.size() == 2);
    CHECK(announced.universe.front().id_scheme == "derived_ir_vol");
    CHECK(announced.universe.front().field == "rate_nvol");
    CHECK(announced.universe.front().external_id == "GBP/10Y/30Y/-2");
    CHECK(announced.universe.back().external_id == "USD/1Y/5Y/ATM");

    const auto answered = feed.answer(
        {.ids =
             {{.id_scheme = "derived_ir_vol", .external_id = "USD/1Y/5Y/ATM", .field = "rate_nvol"},
              {.id_scheme = "derived_ir_vol", .external_id = "USD/1Y/5Y/50", .field = "rate_nvol"}},
         .image = {}});
    REQUIRE(answered.accepted.size() == 1);
    CHECK(answered.accepted.front().external_id == "USD/1Y/5Y/ATM");
    REQUIRE(answered.rejected.size() == 1);
    CHECK(answered.rejected.front().id.external_id == "USD/1Y/5Y/50");
    CHECK(answered.rejected.front().reason == "unknown");
}

TEST_CASE("a_refresh_sends_each_demanded_cell_once_a_day",
          "[derived_ir_vol][derived_ir_vol_feed]") {
    derived_ir_vol_feed feed(
        "derived_ir_vol",
        "orestudio",
        {.terms =
             [&](const std::string&) {
                 return std::expected<std::vector<derived_ir_history>, std::string>(
                     std::vector<derived_ir_history>{
                         {.term = "2Y", .levels = ir_wandering_rate(400, 7)},
                         {.term = "5Y", .levels = ir_wandering_rate(400, 8)}});
             },
         .model =
             [](const std::string&) {
                 return hull_white_at_005();
             }});
    feed.set_universe({"USD/3M/2Y/ATM", "USD/3M/2Y/+1", "USD/3M/5Y/ATM"});

    // A currency's surface is derived once, however many of its cells a party demands, and each
    // demanded cell goes out with the day the histories reach.
    const auto two_cells = feed.demand(
        {.ids =
             {{.id_scheme = "derived_ir_vol", .external_id = "USD/3M/2Y/ATM", .field = "rate_nvol"},
              {.id_scheme = "derived_ir_vol", .external_id = "USD/3M/2Y/+1", .field = "rate_nvol"}},
         .image = {}});
    CHECK(two_cells.accepted.size() == 2);

    std::vector<ores::marketdata::messaging::adapter_tick> sent;
    const auto publish = [&](const ores::marketdata::messaging::adapter_tick& tick) {
        sent.push_back(tick);
    };
    const auto today =
        std::chrono::year_month_day{sys_days{std::chrono::year{2027} / std::chrono::December / 31}};
    CHECK(feed.refresh(today, publish) == 2);
    REQUIRE(sent.size() == 2);
    // The run states the cells in its own order, so the set is what is stated, not a sequence.
    std::set<std::string> ids;
    for (const auto& tick : sent)
        ids.insert(tick.external_id);
    CHECK(ids == std::set<std::string>{"USD/3M/2Y/+1", "USD/3M/2Y/ATM"});
    CHECK(sent.front().id_scheme == "derived_ir_vol");
    CHECK(sent.front().field == "rate_nvol");
    for (const auto& tick : sent)
        CHECK(std::stod(tick.value) > 0.0);

    // The day is sent, so a second pass over the same histories sends nothing.
    CHECK(feed.refresh(today, publish) == 0);
    CHECK(sent.size() == 2);

    // A cell a party needs for the first time is named in the demand's image, and is sent again
    // with the day it already went out, as a vendor sends a new subscriber its last value.
    feed.demand(
        {.ids =
             {{.id_scheme = "derived_ir_vol", .external_id = "USD/3M/2Y/ATM", .field = "rate_nvol"},
              {.id_scheme = "derived_ir_vol", .external_id = "USD/3M/2Y/+1", .field = "rate_nvol"}},
         .image = {{.id_scheme = "derived_ir_vol",
                    .external_id = "USD/3M/2Y/ATM",
                    .field = "rate_nvol"}}});
    CHECK(feed.refresh(today, publish) == 1);
    CHECK(sent.back().external_id == "USD/3M/2Y/ATM");
}

TEST_CASE("a_currency_the_store_holds_no_history_for_is_refused_by_name",
          "[derived_ir_vol][derived_ir_vol_feed]") {
    derived_ir_vol_feed feed(
        "derived_ir_vol",
        "orestudio",
        {.terms =
             [](const std::string& ccy) {
                 if (ccy != "USD")
                     return std::expected<std::vector<derived_ir_history>, std::string>(
                         std::unexpected("no history"));
                 return std::expected<std::vector<derived_ir_history>, std::string>(
                     std::vector<derived_ir_history>{
                         {.term = "2Y", .levels = ir_wandering_rate(400, 7)}});
             },
         .model =
             [](const std::string&) {
                 return hull_white_at_005();
             }});
    feed.set_universe({"USD/3M/2Y/ATM", "GBP/3M/2Y/ATM"});

    // Only GBP is demanded, and the store holds no history for it, so the pass states that and
    // sends nothing rather than stating a quote nobody could measure.
    feed.demand({.ids = {{.id_scheme = "derived_ir_vol",
                          .external_id = "GBP/3M/2Y/ATM",
                          .field = "rate_nvol"}},
                 .image = {}});
    std::vector<ores::marketdata::messaging::adapter_tick> sent;
    const auto today =
        std::chrono::year_month_day{sys_days{std::chrono::year{2027} / std::chrono::December / 31}};
    CHECK(feed.refresh(today, [&](const auto& tick) { sent.push_back(tick); }) == 0);
    CHECK(sent.empty());
    REQUIRE(feed.failures().size() == 1);
    CHECK(feed.failures().front() == "GBP: no history");

    // The currency the store does hold a history for is served, so one refusal costs only itself.
    feed.demand({.ids = {{.id_scheme = "derived_ir_vol",
                          .external_id = "USD/3M/2Y/ATM",
                          .field = "rate_nvol"}},
                 .image = {}});
    CHECK(feed.refresh(today, [&](const auto& tick) { sent.push_back(tick); }) == 1);
    CHECK(feed.failures().empty());
}

TEST_CASE("a_cell_goes_out_once_for_each_day_the_histories_reach",
          "[derived_ir_vol][derived_ir_vol_feed]") {
    // The history grows by a day between the two reads, and the level it reaches is the same walk
    // one step longer, so the second read states the day after the first.
    std::vector<ores::analytics::quant::math::dated_level> two_year = ir_wandering_rate(400, 7);
    derived_ir_vol_feed feed(
        "derived_ir_vol",
        "orestudio",
        {.terms =
             [&](const std::string&) {
                 return std::expected<std::vector<derived_ir_history>, std::string>(
                     std::vector<derived_ir_history>{{.term = "2Y", .levels = two_year}});
             },
         .model =
             [](const std::string&) {
                 return hull_white_at_005();
             }});
    feed.set_universe({"USD/3M/2Y/ATM"});
    feed.demand({.ids = {{.id_scheme = "derived_ir_vol",
                          .external_id = "USD/3M/2Y/ATM",
                          .field = "rate_nvol"}},
                 .image = {}});

    std::vector<ores::marketdata::messaging::adapter_tick> sent;
    const auto publish = [&](const ores::marketdata::messaging::adapter_tick& tick) {
        sent.push_back(tick);
    };
    const auto today =
        std::chrono::year_month_day{sys_days{std::chrono::year{2027} / std::chrono::December / 31}};
    CHECK(feed.refresh(today, publish) == 1);
    const auto first_day = sent.back().vendor_time;

    // The same day again is nothing: the cell has gone out for it.
    CHECK(feed.refresh(today, publish) == 0);

    // A newer day is a new quote, and a party that joined on the first day receives it.
    two_year = ir_wandering_rate(401, 7);
    CHECK(feed.refresh(today, publish) == 1);
    CHECK(sent.back().vendor_time > first_day);
}

TEST_CASE("an_explanation_replays_the_surface_as_it_stood_on_an_earlier_day",
          "[derived_ir_vol][derived_ir_vol_feed]") {
    const auto two_year = ir_wandering_rate(400, 7);
    const auto five_year = ir_wandering_rate(400, 8);
    derived_ir_vol_feed feed(
        "derived_ir_vol",
        "orestudio",
        {.terms =
             [&](const std::string& ccy) {
                 if (ccy != "USD")
                     return std::expected<std::vector<derived_ir_history>, std::string>(
                         std::unexpected("no history"));
                 return std::expected<std::vector<derived_ir_history>, std::string>(
                     std::vector<derived_ir_history>{{.term = "2Y", .levels = two_year},
                                                     {.term = "5Y", .levels = five_year}});
             },
         .model =
             [](const std::string&) {
                 return hull_white_at_005();
             }},
        {},
        {});
    feed.set_universe({"USD/3M/2Y/ATM", "USD/3M/5Y/ATM"});

    const auto latest = feed.explain("USD", std::nullopt);
    REQUIRE(latest.has_value());
    CHECK(latest->run.as_of == two_year.back().date);
    CHECK(latest->model.mean_reversion == 0.05);
    REQUIRE_FALSE(latest->run.quotes.empty());

    // A day before the newest is the surface as it stood then: the history after it is not read,
    // so its quotes differ from today's and the run says which day it states.
    const auto earlier = two_year[300].date;
    const auto replay = feed.explain("USD", earlier);
    REQUIRE(replay.has_value());
    CHECK(replay->run.as_of == earlier);
    REQUIRE_FALSE(replay->run.quotes.empty());
    CHECK(replay->run.quotes.front().level != latest->run.quotes.front().level);

    // Nothing is a failure of the source, which still has none to report.
    CHECK(feed.failures().empty());
}

TEST_CASE("an_explanation_of_a_currency_the_source_does_not_quote_is_refused_by_name",
          "[derived_ir_vol][derived_ir_vol_feed]") {
    derived_ir_vol_feed feed(
        "derived_ir_vol",
        "orestudio",
        {.terms =
             [](const std::string&) {
                 return std::expected<std::vector<derived_ir_history>, std::string>(
                     std::unexpected("no history"));
             }},
        {},
        {});
    feed.set_universe({"USD/3M/2Y/ATM"});

    const auto refused = feed.explain("GBP", std::nullopt);
    REQUIRE_FALSE(refused.has_value());
    CHECK(refused.error() == "the source quotes no GBP");
    CHECK(feed.quotes("USD"));
    CHECK_FALSE(feed.quotes("GBP"));
}

TEST_CASE("a_projection_states_each_cell_once_with_the_chain_its_strikes_share",
          "[derived_ir_vol][derived_ir_projection]") {
    const auto two_year = ir_wandering_rate(400, 7);
    const auto five_year = ir_wandering_rate(400, 8);
    derived_ir_vol_feed feed(
        "derived_ir_vol",
        "orestudio",
        {.terms =
             [&](const std::string&) {
                 return std::expected<std::vector<derived_ir_history>, std::string>(
                     std::vector<derived_ir_history>{{.term = "5Y", .levels = five_year},
                                                     {.term = "2Y", .levels = two_year}});
             },
         .model =
             [](const std::string&) {
                 return hull_white_at_005();
             }},
        {},
        {});
    feed.set_universe({"USD/3M/2Y/ATM", "USD/3M/5Y/ATM", "USD/1Y/2Y/ATM"});
    const auto explanation = feed.explain("USD", std::nullopt);
    REQUIRE(explanation.has_value());

    const auto out = derived_ir_projection_of(*explanation);
    CHECK(out.success);
    CHECK(out.ccy == "USD");
    CHECK(out.model == "hull_white");
    CHECK(out.expiries == std::vector<std::string>{"3M", "1Y"});
    // The terms are ordered by their length, whatever order the history arrived in.
    CHECK(out.terms == std::vector<std::string>{"2Y", "5Y"});
    CHECK(out.as_of == std::format("{:%F}", std::chrono::sys_days{two_year.back().date}));

    // Five strikes of a cell are one cell, and the quotes are its ladder.
    REQUIRE(out.cells.size() == explanation->run.quotes.size() / 5);
    for (const auto& cell : out.cells) {
        REQUIRE(cell.quotes.size() == 5);
        CHECK(cell.quotes[2].strike == "ATM");
        // The chain closes: the level carried by the factor is the physical ATM, the premium
        // lifts it to the implied ATM, and alpha is pinned there.
        CHECK(cell.level * cell.expiry_factor == Catch::Approx(cell.atm));
        CHECK(cell.atm * (1.0 + cell.risk_premium) == Catch::Approx(cell.implied_atm));
        CHECK(cell.alpha == cell.implied_atm);
        CHECK(cell.quotes[2].volatility == Catch::Approx(cell.implied_atm));
    }
}
