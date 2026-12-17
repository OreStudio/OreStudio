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
#include "ores.marketdata.core/vendor/bloomberg_notation.hpp"
#include "ores.marketdata.core/vendor/demo_notation.hpp"
#include "ores.marketdata.core/vendor/lseg_notation.hpp"
#include "ores.marketdata.core/vendor/provider_notation.hpp"
#include "ores.testing/project_root.hpp"
#include <algorithm>
#include <catch2/catch_test_macros.hpp>
#include <fstream>
#include <map>
#include <sstream>
#include <string>
#include <vector>

// The notations of the providers are independent classes: they need no database, no NATS and no
// catalogue. This file tests them on their own, against a corpus of ids and descriptions kept
// under corpus/vendor_notation. The corpus is data a person can read and extend, and the
// expectations in it come from the providers' documented examples, not from the code under test.
//
// Three things are proved for every provider:
// - every id in the corpus reads as the corpus says, or is refused for the reason it says;
// - every description in the corpus writes as the corpus says, or is refused for the reason it
//   says;
// - what a notation reads it writes back, and what it writes it reads back, so a notation
//   never turns an id into another id or a description into another description.

namespace {

namespace vendor = ores::marketdata::vendor;
namespace messaging = ores::marketdata::messaging;

const std::vector<std::string> providers{"bloomberg", "lseg", "demo"};

std::vector<std::string> split(const std::string& line, char separator) {
    std::vector<std::string> out;
    std::string cell;
    std::istringstream in(line);
    while (std::getline(in, cell, separator))
        out.push_back(cell);
    // getline drops an empty last cell, which a row with an empty field ends in.
    if (!line.empty() && line.back() == separator)
        out.emplace_back();
    return out;
}

// The rows of a corpus file: a comment line starts with '#', and a blank line is skipped.
std::vector<std::string> rows_of(const std::string& name) {
    const auto path = ores::testing::project_root::resolve(
        "projects/ores.marketdata/core/tests/corpus/vendor_notation/" + name);
    std::ifstream in(path);
    REQUIRE(in.good());
    std::vector<std::string> rows;
    for (std::string line; std::getline(in, line);)
        if (!line.empty() && line.front() != '#')
            rows.push_back(line);
    REQUIRE_FALSE(rows.empty());
    return rows;
}

vendor::price_side side_named(const std::string& text) {
    static const std::map<std::string, vendor::price_side> sides{{"last", vendor::price_side::last},
                                                                 {"bid", vendor::price_side::bid},
                                                                 {"ask", vendor::price_side::ask},
                                                                 {"mid", vendor::price_side::mid}};
    return sides.at(text);
}

vendor::notation_error::kind kind_named(const std::string& text) {
    using kind = vendor::notation_error::kind;
    static const std::map<std::string, kind> kinds{{"wrong_scheme", kind::wrong_scheme},
                                                   {"wrong_field", kind::wrong_field},
                                                   {"malformed", kind::malformed},
                                                   {"unsupported", kind::unsupported},
                                                   {"not_representable", kind::not_representable}};
    return kinds.at(text);
}

const vendor::provider_notation& notation(const std::string& provider) {
    const auto* found = vendor::notation_of(provider);
    REQUIRE(found != nullptr);
    return *found;
}

vendor::quote_description fx(std::string base, std::string quote, vendor::price_side side) {
    return vendor::fx_spot_quote{std::move(base), std::move(quote), side};
}

vendor::quote_description pillar(std::string currency,
                                 std::string family,
                                 std::string instrument,
                                 std::string start,
                                 std::string end) {
    return vendor::ir_curve_pillar{std::move(currency),
                                   std::move(family),
                                   std::move(instrument),
                                   std::move(start),
                                   std::move(end)};
}

} // namespace

TEST_CASE("the_registry_lists_the_providers_that_have_a_notation", "[vendor_notation][corpus]") {
    for (const auto& provider : providers) {
        const auto* found = vendor::notation_of(provider);
        REQUIRE(found != nullptr);
        CHECK(found->provider() == provider);
    }
    // ICE and Tradeweb have a notation, but no corpus here: their own test files prove the
    // spellings of the curves their feeds quote.
    CHECK(vendor::notation_of("ice") != nullptr);
    CHECK(vendor::notation_of("tradeweb") != nullptr);
    CHECK(vendor::notation_of("ore") == nullptr);
    CHECK(vendor::notation_of("") == nullptr);
}

TEST_CASE("every_id_in_the_corpus_reads_as_the_corpus_says_and_roundtrips",
          "[vendor_notation][corpus]") {
    for (const auto& provider : providers) {
        const auto& sut = notation(provider);
        std::size_t valid = 0;
        std::size_t refused = 0;
        for (const auto& row : rows_of("ids_" + provider + ".csv")) {
            INFO(provider << ": " << row);
            const auto cells = split(row, ',');
            REQUIRE(cells.size() == 4);
            const messaging::vendor_id id{
                .id_scheme = cells[0], .external_id = cells[1], .field = cells[2]};
            const auto outcome = split(cells[3], ' ');

            const auto read = sut.read(id);
            if (outcome[0] == "fx" || outcome[0] == "pillar") {
                REQUIRE(read.has_value());
                if (outcome[0] == "fx") {
                    REQUIRE(outcome.size() == 4);
                    CHECK(*read == fx(outcome[1], outcome[2], side_named(outcome[3])));
                } else {
                    REQUIRE(outcome.size() == 6);
                    CHECK(*read ==
                          pillar(outcome[1], outcome[2], outcome[3], outcome[4], outcome[5]));
                }
                // The id is canonical: writing what was read gives the same id.
                const auto written = sut.write(*read);
                REQUIRE(written.has_value());
                CHECK(written->id_scheme == id.id_scheme);
                CHECK(written->external_id == id.external_id);
                CHECK(written->field == id.field);
                ++valid;
            } else {
                REQUIRE(outcome[0] == "error");
                REQUIRE_FALSE(read.has_value());
                CHECK(read.error().reason == kind_named(outcome[1]));
                CHECK_FALSE(read.error().message.empty());
                ++refused;
            }
        }
        CHECK(valid > 20);
        CHECK(refused > 5);
    }
}

TEST_CASE("every_pillar_in_the_corpus_writes_as_the_corpus_says_and_roundtrips",
          "[long_running][vendor_notation][corpus]") {
    std::size_t written_ids = 0;
    std::size_t refusals = 0;
    for (const auto& row : rows_of("ir_curve_pillar_descriptions.csv")) {
        INFO(row);
        const auto cells = split(row, ',');
        REQUIRE(cells.size() == 8);
        const auto description = pillar(cells[0], cells[1], cells[2], cells[3], cells[4]);
        for (std::size_t i = 0; i < providers.size(); ++i) {
            INFO(providers[i] << ": " << cells[5 + i]);
            const auto& sut = notation(providers[i]);
            const auto& expected = cells[5 + i];
            const auto written = sut.write(description);
            if (expected.starts_with("error:")) {
                REQUIRE_FALSE(written.has_value());
                CHECK(written.error().reason == kind_named(expected.substr(6)));
                ++refusals;
                continue;
            }
            const auto parts = split(expected, '|');
            REQUIRE(parts.size() == 2);
            REQUIRE(written.has_value());
            CHECK(written->id_scheme == sut.id_scheme());
            CHECK(written->external_id == parts[0]);
            CHECK(written->field == parts[1]);
            // What a notation writes it reads back as the same description.
            const auto read = sut.read(*written);
            REQUIRE(read.has_value());
            CHECK(*read == description);
            ++written_ids;
        }
    }
    CHECK(written_ids >= 27);
    CHECK(refusals >= 33);
}

TEST_CASE("a_pair_is_not_read_as_a_pillar_and_a_pillar_is_not_read_as_a_pair",
          "[vendor_notation][corpus]") {
    const std::vector<messaging::vendor_id> pairs{{"bbg_ticker", "EURUSD Curncy", "PX_LAST"},
                                                  {"ric", "EUR=", "BID"},
                                                  {"demo_key", "EUR/USD", "value"}};
    const std::vector<messaging::vendor_id> pillars{
        {"bbg_ticker", "USD SOFR DEPO SPOT 3M Curncy", "PX_LAST"},
        {"ric", "USDSOFR.DEPO.SPOT.3M=", "BID"},
        {"demo_key", "USD/sofr/DEPO/SPOT/3M", "value"}};

    for (const auto& provider : providers) {
        const auto& sut = notation(provider);
        for (const auto& pair : pairs) {
            if (pair.id_scheme != sut.id_scheme())
                continue;
            const auto read = sut.read(pair);
            REQUIRE(read.has_value());
            CHECK(std::holds_alternative<vendor::fx_spot_quote>(*read));
        }
        for (const auto& one : pillars) {
            if (one.id_scheme != sut.id_scheme())
                continue;
            const auto read = sut.read(one);
            REQUIRE(read.has_value());
            CHECK(std::holds_alternative<vendor::ir_curve_pillar>(*read));
        }
    }
}

TEST_CASE("every_description_in_the_corpus_writes_as_the_corpus_says_and_roundtrips",
          "[vendor_notation][corpus]") {
    std::size_t written_ids = 0;
    std::size_t refusals = 0;
    for (const auto& row : rows_of("fx_spot_descriptions.csv")) {
        INFO(row);
        const auto cells = split(row, ',');
        REQUIRE(cells.size() == 6);
        const auto description = fx(cells[0], cells[1], side_named(cells[2]));
        for (std::size_t i = 0; i < providers.size(); ++i) {
            INFO(providers[i] << ": " << cells[3 + i]);
            const auto& sut = notation(providers[i]);
            const auto& expected = cells[3 + i];
            const auto written = sut.write(description);
            if (expected.starts_with("error:")) {
                REQUIRE_FALSE(written.has_value());
                CHECK(written.error().reason == kind_named(expected.substr(6)));
                ++refusals;
                continue;
            }
            const auto parts = split(expected, '|');
            REQUIRE(parts.size() == 2);
            REQUIRE(written.has_value());
            CHECK(written->id_scheme == sut.id_scheme());
            CHECK(written->external_id == parts[0]);
            CHECK(written->field == parts[1]);
            // What a notation writes it reads back as the same description.
            const auto read = sut.read(*written);
            REQUIRE(read.has_value());
            CHECK(*read == description);
            ++written_ids;
        }
    }
    CHECK(written_ids > 200);
    CHECK(refusals > 50);
}

TEST_CASE("no_notation_writes_an_id_that_reads_as_another_description",
          "[vendor_notation][corpus]") {
    // The property over a grid the corpus does not list: every ordered pair of a set of
    // currencies, with every side, through every notation.
    const std::vector<std::string> currencies{
        "USD", "EUR", "GBP", "JPY", "CHF", "AUD", "NZD", "CAD", "SEK", "NOK", "MXN", "ZAR"};
    std::size_t checked = 0;
    for (const auto& provider : providers) {
        const auto& sut = notation(provider);
        for (const auto& base : currencies)
            for (const auto& quote : currencies)
                for (const auto side : {vendor::price_side::last,
                                        vendor::price_side::bid,
                                        vendor::price_side::ask,
                                        vendor::price_side::mid}) {
                    const auto description = fx(base, quote, side);
                    const auto written = sut.write(description);
                    if (!written)
                        continue;
                    const auto read = sut.read(*written);
                    INFO(provider << " " << base << "/" << quote);
                    REQUIRE(read.has_value());
                    CHECK(*read == description);
                    ++checked;
                }
    }
    CHECK(checked > 500);
}

TEST_CASE("a_damaged_id_is_refused_or_read_as_exactly_that_id", "[vendor_notation][corpus]") {
    // Take each valid id of the corpus and damage it one character at a time. A notation that
    // reads the damaged id must write the damaged id back, so it never repairs an id quietly or
    // reads a different one.
    std::size_t damaged = 0;
    std::size_t still_read = 0;
    for (const auto& provider : providers) {
        const auto& sut = notation(provider);
        for (const auto& row : rows_of("ids_" + provider + ".csv")) {
            const auto cells = split(row, ',');
            const auto outcome = split(cells[3], ' ')[0];
            if (outcome != "fx" && outcome != "pillar")
                continue;
            const messaging::vendor_id id{
                .id_scheme = cells[0], .external_id = cells[1], .field = cells[2]};
            for (std::size_t i = 0; i < id.external_id.size(); ++i) {
                for (const char replacement : {'!', 'x', '0', ' ', '='}) {
                    auto bad = id;
                    bad.external_id[i] = replacement;
                    ++damaged;
                    const auto read = sut.read(bad);
                    if (!read)
                        continue;
                    ++still_read;
                    const auto written = sut.write(*read);
                    INFO(provider << ": '" << bad.external_id << "'");
                    REQUIRE(written.has_value());
                    CHECK(written->external_id == bad.external_id);
                    CHECK(written->field == bad.field);
                }
            }
            auto cut = id;
            while (!cut.external_id.empty()) {
                cut.external_id.pop_back();
                ++damaged;
                const auto read = sut.read(cut);
                if (!read)
                    continue;
                ++still_read;
                const auto written = sut.write(*read);
                INFO(provider << ": '" << cut.external_id << "'");
                REQUIRE(written.has_value());
                CHECK(written->external_id == cut.external_id);
            }
        }
    }
    CHECK(damaged > 3000);
    CHECK(still_read < damaged);
}

TEST_CASE("the_primary_side_of_each_notation_is_a_field_it_writes", "[vendor_notation][corpus]") {
    for (const auto& provider : providers) {
        const auto& sut = notation(provider);
        const auto written = sut.write(fx("EUR", "GBP", sut.primary_side()));
        INFO(provider);
        CHECK(written.has_value());
        CHECK(written->id_scheme == sut.id_scheme());
    }
}

TEST_CASE("a_notation_names_the_scheme_it_refuses_a_foreign_id_with", "[vendor_notation][corpus]") {
    const messaging::vendor_id bloomberg{"bbg_ticker", "EURUSD Curncy", "PX_LAST"};
    const messaging::vendor_id lseg{"ric", "EUR=", "BID"};
    const messaging::vendor_id demo{"demo_key", "EUR/USD", "value"};

    for (const auto& provider : providers) {
        const auto& sut = notation(provider);
        for (const auto* foreign : {&bloomberg, &lseg, &demo}) {
            if (foreign->id_scheme == sut.id_scheme())
                continue;
            const auto read = sut.read(*foreign);
            REQUIRE_FALSE(read.has_value());
            CHECK(read.error().reason == vendor::notation_error::kind::wrong_scheme);
        }
    }
}

TEST_CASE("a_bloomberg_volatility_ticker_names_its_pair_expiry_and_label_and_roundtrips",
          "[vendor_notation]") {
    const auto& sut = *vendor::notation_of("bloomberg");
    const std::vector<std::pair<std::string, vendor::fx_option_quote>> cases{
        {"EURUSDV1Y Curncy", {"EUR", "USD", "1Y", "ATM"}},
        {"EURUSD25R1W Curncy", {"EUR", "USD", "1W", "25RR"}},
        {"USDJPY10R18M Curncy", {"USD", "JPY", "18M", "10RR"}},
        {"GBPUSD25B10Y Curncy", {"GBP", "USD", "10Y", "25BF"}},
        {"AUDUSD10B3M Curncy", {"AUD", "USD", "3M", "10BF"}}};
    for (const auto& [ticker, quote] : cases) {
        INFO(ticker);
        const auto written = sut.write(vendor::quote_description{quote});
        REQUIRE(written);
        CHECK(written->id_scheme == "bbg_ticker");
        CHECK(written->external_id == ticker);
        CHECK(written->field == "PX_LAST");
        const auto read = sut.read(*written);
        REQUIRE(read);
        CHECK(*read == vendor::quote_description{quote});
    }

    // A volatility ticker is not a spot ticker, and a spot ticker is not a volatility one.
    const auto spot =
        sut.read({.id_scheme = "bbg_ticker", .external_id = "EURUSD Curncy", .field = "PX_LAST"});
    REQUIRE(spot);
    CHECK(std::holds_alternative<vendor::fx_spot_quote>(*spot));

    CHECK_FALSE(
        sut.write(vendor::quote_description{vendor::fx_option_quote{"EUR", "USD", "1Y", "15RR"}}));
    CHECK_FALSE(
        sut.write(vendor::quote_description{vendor::fx_option_quote{"EUR", "USD", "0Y", "ATM"}}));
    CHECK_FALSE(
        sut.write(vendor::quote_description{vendor::fx_option_quote{"EUR", "EUR", "1Y", "ATM"}}));
    CHECK_FALSE(sut.read(
        {.id_scheme = "bbg_ticker", .external_id = "EURUSDV1Y Curncy", .field = "PX_BID"}));
    // An expiry is a count of days, weeks, months or years from one up: no overnight, no zero.
    for (const auto* tenor : {"ON", "0M"}) {
        CHECK_FALSE(sut.write(
            vendor::quote_description{vendor::fx_option_quote{"EUR", "USD", tenor, "ATM"}}));
        const auto read = sut.read({.id_scheme = "bbg_ticker",
                                    .external_id = std::string("EURUSDV") + tenor + " Curncy",
                                    .field = "PX_LAST"});
        CHECK_FALSE((read && std::holds_alternative<vendor::fx_option_quote>(*read)));
    }
    // Another notation does not write a volatility point. Demo's refusal is what keeps the
    // latent surface's clean contributor off every adapter.
    for (const auto* provider : {"lseg", "demo"}) {
        INFO(provider);
        CHECK_FALSE(vendor::notation_of(provider)->write(
            vendor::quote_description{vendor::fx_option_quote{"EUR", "USD", "1Y", "ATM"}}));
    }
}

TEST_CASE("an_ice_or_tradeweb_volatility_id_names_its_pair_expiry_and_label_and_roundtrips",
          "[vendor_notation]") {
    const std::vector<std::pair<std::string, vendor::fx_option_quote>> cases{
        {"EURUSD.VOL.ATM.1Y=", {"EUR", "USD", "1Y", "ATM"}},
        {"EURUSD.VOL.25RR.1W=", {"EUR", "USD", "1W", "25RR"}},
        {"USDJPY.VOL.10RR.18M=", {"USD", "JPY", "18M", "10RR"}},
        {"GBPUSD.VOL.25BF.10Y=", {"GBP", "USD", "10Y", "25BF"}},
        {"AUDUSD.VOL.10BF.3M=", {"AUD", "USD", "3M", "10BF"}}};
    for (const auto& [provider, scheme] :
         {std::pair<std::string, std::string>{"ice", "ice_ticker"},
          std::pair<std::string, std::string>{"tradeweb", "tradeweb_ticker"}}) {
        INFO(provider);
        const auto& sut = *vendor::notation_of(provider);
        for (const auto& [external_id, quote] : cases) {
            INFO(external_id);
            const auto written = sut.write(vendor::quote_description{quote});
            REQUIRE(written);
            CHECK(written->id_scheme == scheme);
            CHECK(written->external_id == external_id);
            CHECK(written->field == "BID");
            const auto read = sut.read(*written);
            REQUIRE(read);
            CHECK(*read == vendor::quote_description{quote});
        }

        // A point is not a pillar: the pillar form still reads as a pillar.
        const auto pillar = sut.read(
            {.id_scheme = scheme, .external_id = "USDLIBOR3M.DEPO.SPOT.6M=", .field = "BID"});
        REQUIRE(pillar);
        CHECK(std::holds_alternative<vendor::ir_curve_pillar>(*pillar));

        CHECK_FALSE(sut.write(
            vendor::quote_description{vendor::fx_option_quote{"EUR", "USD", "1Y", "15RR"}}));
        CHECK_FALSE(sut.write(
            vendor::quote_description{vendor::fx_option_quote{"EUR", "USD", "0Y", "ATM"}}));
        CHECK_FALSE(sut.write(
            vendor::quote_description{vendor::fx_option_quote{"EUR", "EUR", "1Y", "ATM"}}));
        CHECK_FALSE(sut.write(
            vendor::quote_description{vendor::fx_option_quote{"EUR", "USD", "ON", "ATM"}}));

        const auto wrong_field =
            sut.read({.id_scheme = scheme, .external_id = "EURUSD.VOL.ATM.1Y=", .field = "ASK"});
        REQUIRE_FALSE(wrong_field);
        CHECK(wrong_field.error().reason == vendor::notation_error::kind::wrong_field);
        const auto same_currency =
            sut.read({.id_scheme = scheme, .external_id = "EUREUR.VOL.ATM.1Y=", .field = "BID"});
        REQUIRE_FALSE(same_currency);
        CHECK(same_currency.error().reason == vendor::notation_error::kind::malformed);
        for (const auto* damaged : {"EURUSD.VOL.15RR.1Y=",
                                    "EURUSD.VOL.ATM.0M=",
                                    "EURUSD.VOL.ATM.1Y",
                                    "EURUSD.VOL.1Y.ATM="}) {
            INFO(damaged);
            const auto read =
                sut.read({.id_scheme = scheme, .external_id = damaged, .field = "BID"});
            REQUIRE_FALSE(read);
            CHECK(read.error().reason == vendor::notation_error::kind::malformed);
        }
    }
}

TEST_CASE("a_swaption_id_names_its_currency_expiry_term_and_level_and_roundtrips",
          "[vendor_notation]") {
    // The ids are synthetic, in each provider's style: ATM carries no word at Bloomberg, and a
    // strike off the money is P or M and its ATM deviations.
    struct expected_ids final {
        vendor::swaption_quote quote;
        std::string bloomberg;
        std::string dot;
    };
    const std::vector<expected_ids> cases{
        {{"USD", "1Y", "10Y", "ATM"}, "USDSN1Y10Y Curncy", "USD.SWVOL.ATM.1Y.10Y="},
        {{"EUR", "3M", "2Y", "-2"}, "EURSN3M2YM2 Curncy", "EUR.SWVOL.M2.3M.2Y="},
        {{"GBP", "10Y", "30Y", "-1"}, "GBPSN10Y30YM1 Curncy", "GBP.SWVOL.M1.10Y.30Y="},
        {{"JPY", "18M", "5Y", "+1"}, "JPYSN18M5YP1 Curncy", "JPY.SWVOL.P1.18M.5Y="},
        {{"USD", "5Y", "5Y", "+2"}, "USDSN5Y5YP2 Curncy", "USD.SWVOL.P2.5Y.5Y="}};
    const auto& bloomberg = *vendor::notation_of("bloomberg");
    for (const auto& c : cases) {
        INFO(c.bloomberg);
        const auto written = bloomberg.write(vendor::quote_description{c.quote});
        REQUIRE(written);
        CHECK(written->external_id == c.bloomberg);
        CHECK(written->field == "PX_LAST");
        const auto read = bloomberg.read(*written);
        REQUIRE(read);
        CHECK(*read == vendor::quote_description{c.quote});
    }
    for (const auto& [provider, scheme] :
         {std::pair<std::string, std::string>{"ice", "ice_ticker"},
          std::pair<std::string, std::string>{"tradeweb", "tradeweb_ticker"}}) {
        INFO(provider);
        const auto& sut = *vendor::notation_of(provider);
        for (const auto& c : cases) {
            INFO(c.dot);
            const auto written = sut.write(vendor::quote_description{c.quote});
            REQUIRE(written);
            CHECK(written->id_scheme == scheme);
            CHECK(written->external_id == c.dot);
            CHECK(written->field == "BID");
            const auto read = sut.read(*written);
            REQUIRE(read);
            CHECK(*read == vendor::quote_description{c.quote});
        }
        CHECK_FALSE(sut.read(
            {.id_scheme = scheme, .external_id = "USD.SWVOL.ATM.1Y.10Y=", .field = "ASK"}));
    }

    // A spot or an FX volatility ticker still reads as before, beside the swaption form.
    const auto spot = bloomberg.read(
        {.id_scheme = "bbg_ticker", .external_id = "EURUSD Curncy", .field = "PX_LAST"});
    REQUIRE(spot);
    CHECK(std::holds_alternative<vendor::fx_spot_quote>(*spot));
    const auto option = bloomberg.read(
        {.id_scheme = "bbg_ticker", .external_id = "EURUSDV1Y Curncy", .field = "PX_LAST"});
    REQUIRE(option);
    CHECK(std::holds_alternative<vendor::fx_option_quote>(*option));

    // A swaption ticker reads as a swaption only: ATM carries no word, so an explicit one is
    // refused, and its point is no FX volatility.
    const auto swaption = bloomberg.read(
        {.id_scheme = "bbg_ticker", .external_id = "USDSN1Y10Y Curncy", .field = "PX_LAST"});
    REQUIRE(swaption);
    CHECK(std::holds_alternative<vendor::swaption_quote>(*swaption));
    CHECK_FALSE(bloomberg.read(
        {.id_scheme = "bbg_ticker", .external_id = "USDSN1Y10YATM Curncy", .field = "PX_LAST"}));
    CHECK_FALSE(bloomberg.read(
        {.id_scheme = "bbg_ticker", .external_id = "USDSN1Y10Y Curncy", .field = "PX_BID"}));

    for (const auto& refused : {vendor::swaption_quote{"USD", "1Y", "10Y", "+3"},
                                vendor::swaption_quote{"USD", "0Y", "10Y", "ATM"},
                                vendor::swaption_quote{"USD", "1Y", "ON", "ATM"},
                                vendor::swaption_quote{"usd", "1Y", "10Y", "ATM"}})
        for (const auto* provider : {"bloomberg", "ice", "tradeweb"}) {
            INFO(provider);
            const auto written =
                vendor::notation_of(provider)->write(vendor::quote_description{refused});
            REQUIRE_FALSE(written);
            CHECK(written.error().reason == vendor::notation_error::kind::not_representable);
        }
}

TEST_CASE("a_cap_id_names_its_index_maturity_and_strike_and_roundtrips", "[vendor_notation]") {
    // A strike is ATM or K and whole basis points, since the dotted ids separate with dots.
    struct expected_ids final {
        vendor::cap_floor_quote quote;
        std::string bloomberg;
        std::string dot;
    };
    const std::vector<expected_ids> cases{
        {{"USD-LIBOR-1M", "5Y", "ATM"},
         "USD LIBOR 1M CAP 5Y ATM Curncy",
         "USD.CAPVOL.LIBOR.1M.5Y.ATM="},
        {{"USD-LIBOR-6M", "10Y", "0.03"},
         "USD LIBOR 6M CAP 10Y K300 Curncy",
         "USD.CAPVOL.LIBOR.6M.10Y.K300="},
        {{"EUR-EURIBOR-3M", "1Y", "0.025"},
         "EUR EURIBOR 3M CAP 1Y K250 Curncy",
         "EUR.CAPVOL.EURIBOR.3M.1Y.K250="},
        {{"USD-SOFR", "20Y", "0.005"}, "USD SOFR CAP 20Y K50 Curncy", "USD.CAPVOL.SOFR.20Y.K50="}};
    const auto& bloomberg = *vendor::notation_of("bloomberg");
    for (const auto& c : cases) {
        INFO(c.bloomberg);
        const auto written = bloomberg.write(vendor::quote_description{c.quote});
        REQUIRE(written);
        CHECK(written->external_id == c.bloomberg);
        CHECK(written->field == "PX_LAST");
        const auto read = bloomberg.read(*written);
        REQUIRE(read);
        CHECK(*read == vendor::quote_description{c.quote});
    }
    for (const auto& [provider, scheme] :
         {std::pair<std::string, std::string>{"ice", "ice_ticker"},
          std::pair<std::string, std::string>{"tradeweb", "tradeweb_ticker"}}) {
        INFO(provider);
        const auto& sut = *vendor::notation_of(provider);
        for (const auto& c : cases) {
            INFO(c.dot);
            const auto written = sut.write(vendor::quote_description{c.quote});
            REQUIRE(written);
            CHECK(written->id_scheme == scheme);
            CHECK(written->external_id == c.dot);
            CHECK(written->field == "BID");
            const auto read = sut.read(*written);
            REQUIRE(read);
            CHECK(*read == vendor::quote_description{c.quote});
        }
        CHECK_FALSE(sut.read(
            {.id_scheme = scheme, .external_id = "USD.CAPVOL.LIBOR.1M.5Y.ATM=", .field = "ASK"}));
        CHECK_FALSE(sut.read(
            {.id_scheme = scheme, .external_id = "USD.CAPVOL.LIBOR.1M.5Y.K030=", .field = "BID"}));
    }

    // A curve pillar still reads as a pillar beside the cap form.
    const auto pillar = bloomberg.read({.id_scheme = "bbg_ticker",
                                        .external_id = "USD SOFR IRS 1Y 5Y Curncy",
                                        .field = "PX_LAST"});
    REQUIRE(pillar);
    CHECK(std::holds_alternative<vendor::ir_curve_pillar>(*pillar));

    // The largest strike a word spells, K99999, reads back; one basis point more has no word.
    const vendor::cap_floor_quote widest{"USD-LIBOR-1M", "5Y", "9.9999"};
    for (const auto* provider : {"bloomberg", "ice", "tradeweb"}) {
        INFO(provider);
        const auto& sut = *vendor::notation_of(provider);
        const auto written = sut.write(vendor::quote_description{widest});
        REQUIRE(written);
        CHECK(written->external_id.find("K99999") != std::string::npos);
        const auto read = sut.read(*written);
        REQUIRE(read);
        CHECK(*read == vendor::quote_description{widest});
    }

    // A strike that is not a whole number of basis points in its shortest text has no word, so no
    // id is written that would read back to another text.
    for (const auto& refused : {vendor::cap_floor_quote{"USD-LIBOR-1M", "5Y", "0.030"},
                                vendor::cap_floor_quote{"USD-LIBOR-1M", "5Y", "0.03005"},
                                vendor::cap_floor_quote{"USD-LIBOR-1M", "5Y", "0.0001"},
                                vendor::cap_floor_quote{"USD-LIBOR-1M", "5Y", "-0.01"},
                                vendor::cap_floor_quote{"USD-LIBOR-1M", "5Y", "10"},
                                vendor::cap_floor_quote{"USD-LIBOR-1M", "0Y", "ATM"},
                                vendor::cap_floor_quote{"LIBOR", "5Y", "ATM"},
                                vendor::cap_floor_quote{"usd-libor-1m", "5Y", "ATM"}})
        for (const auto* provider : {"bloomberg", "ice", "tradeweb", "demo"}) {
            INFO(provider);
            INFO(refused.strike);
            const auto written =
                vendor::notation_of(provider)->write(vendor::quote_description{refused});
            REQUIRE_FALSE(written);
            CHECK(written.error().reason == vendor::notation_error::kind::not_representable);
        }
}
