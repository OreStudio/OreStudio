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
#include "ores.marketdata.api/domain/adapter_limits.hpp"
#include "ores.marketdata.service/app/adapter_tick_translator.hpp"
#include <boost/uuid/random_generator.hpp>
#include <catch2/catch_test_macros.hpp>
#include <chrono>
#include <string>

namespace {

using namespace std::chrono_literals;
using ores::marketdata::service::app::adapter_tick_drop;
using ores::marketdata::service::app::adapter_tick_translator;
using ores::marketdata::service::app::rate_conventions;
using ores::marketdata::service::app::tick_class;

const std::string eur_usd_spot = "oresmd://fx/EUR?type=quote&instrument=fx_spot&quote=rate&ccy=USD";
const std::string ecb_eur_usd_fixing = "oresmd://fx/EUR?type=fixing&index=fx&source=ECB&ccy=USD";

struct catalogue {
    ores::marketdata::domain::feed live;
    ores::marketdata::domain::feed simulated;
    ores::marketdata::domain::market_data_vendor_instrument instrument;
    ores::marketdata::domain::market_data_mapping mapping;
    std::chrono::system_clock::time_point now = std::chrono::system_clock::now();

    catalogue() {
        boost::uuids::random_generator gen;
        live.id = gen();
        live.name = "bloomberg-live";
        live.publisher_code = "bloomberg";
        live.session_code = "frankfurter-eu";
        simulated.id = gen();
        simulated.name = "bloomberg-sim";
        simulated.publisher_code = "bloomberg";
        simulated.session_code = "synthetic-local";
        instrument.id = gen();
        instrument.provider_code = "bloomberg";
        instrument.id_scheme = "bbg_ticker";
        instrument.external_id = "EURUSD Curncy";
        instrument.field = "PX_LAST";
        mapping.id = gen();
        mapping.vendor_instrument_id = instrument.id;
        mapping.oresmd_uri = eur_usd_spot;
        mapping.effective_from = now - 24h;
    }

    adapter_tick_translator translator() const {
        return adapter_tick_translator({live, simulated}, {instrument}, {mapping}, {});
    }

    ores::marketdata::messaging::adapter_tick tick(const std::string& value = "1.0842") const {
        ores::marketdata::messaging::adapter_tick t;
        t.id_scheme = "bbg_ticker";
        t.external_id = "EURUSD Curncy";
        t.field = "PX_LAST";
        t.value = value;
        t.vendor_time = now - 1s;
        t.sequence = 1;
        return t;
    }
};

}

TEST_CASE("a_mapped_tick_becomes_the_tick_of_its_item_and_source",
          "[app][adapter_tick_translator]") {
    catalogue c;
    auto sut = c.translator();

    const auto out = sut.translate("bloomberg-live", c.tick(), c.now);

    REQUIRE(out.has_value());
    CHECK(out->tick.oresmd_uri == eur_usd_spot);
    CHECK(out->tick.value == "1.0842");
    CHECK(out->tick.source == "bloomberg-live");
    CHECK(out->tick.observation_time == c.now - 1s);
    CHECK(out->provider_code == "bloomberg");
    CHECK(out->feed_id == c.live.id);
}


namespace {

const std::string boc_cad_idr_fixing = "oresmd://fx/CAD?type=fixing&index=fx&source=BOC&ccy=IDR";
const std::string boc_cad_usd_fixing = "oresmd://fx/CAD?type=fixing&index=fx&source=BOC&ccy=USD";

/// The rupiah's rounding, as the reference data states it: no pair names CAD/IDR, so a rate of
/// it falls to the places the reference data defaults a pair to.
rate_conventions idr_rounding() {
    rate_conventions conventions;
    conventions.rounding_types.emplace("IDR", "Closest");
    return conventions;
}

/// The dollar's conventions: USD/CAD is a pair the reference data names, and the dollar's own
/// places are the two an amount carries and not the four a rate does.
rate_conventions usd_rounding() {
    rate_conventions conventions;
    conventions.rounding_types.emplace("USD", "Closest");
    conventions.pair_places.emplace("USD/CAD", 4);
    return conventions;
}

/// The Bank of Canada's exchange rate source, which states the pair in its id.
struct fx_catalogue final {
    ores::marketdata::domain::feed source;
    ores::marketdata::domain::market_data_vendor_instrument instrument;
    ores::marketdata::domain::market_data_mapping mapping;
    std::chrono::system_clock::time_point now = std::chrono::system_clock::now();

    explicit fx_catalogue(const std::string& published_pair,
                          const std::string& item = boc_cad_idr_fixing) {
        boost::uuids::random_generator gen;
        source.id = gen();
        source.name = "boc-idr";
        source.publisher_code = "boc";
        source.session_code = "boc-valet";
        instrument.id = gen();
        instrument.provider_code = "boc";
        instrument.id_scheme = "pair";
        instrument.external_id = published_pair;
        instrument.field = "v";
        mapping.id = gen();
        mapping.vendor_instrument_id = instrument.id;
        mapping.oresmd_uri = item;
        mapping.effective_from = now - 24h;
    }

    ores::marketdata::messaging::adapter_tick tick(const std::string& value) const {
        ores::marketdata::messaging::adapter_tick t;
        t.id_scheme = "pair";
        t.external_id = instrument.external_id;
        t.field = "v";
        t.value = value;
        t.vendor_time = now - 1s;
        t.sequence = 1;
        return t;
    }
};

}

TEST_CASE("a_rate_the_publisher_states_the_other_way_is_turned_to_the_items_pair",
          "[app][adapter_tick_translator]") {
    fx_catalogue c("IDR/CAD");
    adapter_tick_translator sut({c.source}, {c.instrument}, {c.mapping}, idr_rounding());

    const auto out = sut.translate("boc-idr", c.tick("0.000077"), c.now);

    REQUIRE(out.has_value());
    CHECK(out->tick.oresmd_uri == boc_cad_idr_fixing);
    CHECK(out->tick.value == "12987.0130");
}

TEST_CASE("a_rate_is_rounded_to_the_places_its_pair_states_and_not_its_amounts",
          "[app][adapter_tick_translator]") {
    // The dollar holds two places as an amount and four as a rate: 1.4372 is 0.6958 dollars a
    // Canadian dollar, and rounding by the amount would store 0.70.
    fx_catalogue c("USD/CAD", boc_cad_usd_fixing);
    adapter_tick_translator sut({c.source}, {c.instrument}, {c.mapping}, usd_rounding());

    const auto out = sut.translate("boc-idr", c.tick("1.4372"), c.now);

    REQUIRE(out.has_value());
    CHECK(out->tick.value == "0.6958");
}

TEST_CASE("a_pair_the_reference_data_does_not_name_is_stated_to_the_default_places",
          "[app][adapter_tick_translator]") {
    // No pair names CAD/IDR, so the rate is stated to the places the reference data defaults a
    // pair to, and not to the rupiah's two, which are the places of an amount.
    fx_catalogue c("IDR/CAD");
    adapter_tick_translator sut({c.source}, {c.instrument}, {c.mapping}, idr_rounding());

    const auto out = sut.translate("boc-idr", c.tick("0.000077"), c.now);

    REQUIRE(out.has_value());
    CHECK(out->tick.value == "12987.0130");
}

TEST_CASE("a_rate_the_publisher_states_in_the_items_pair_is_kept_as_published",
          "[app][adapter_tick_translator]") {
    fx_catalogue c("CAD/IDR");
    adapter_tick_translator sut({c.source}, {c.instrument}, {c.mapping}, idr_rounding());

    const auto out = sut.translate("boc-idr", c.tick("12987.0130"), c.now);

    REQUIRE(out.has_value());
    CHECK(out->tick.value == "12987.0130");
}

TEST_CASE("a_rate_of_a_currency_the_catalogue_does_not_round_is_dropped",
          "[app][adapter_tick_translator]") {
    fx_catalogue c("IDR/CAD");
    adapter_tick_translator sut({c.source}, {c.instrument}, {c.mapping}, {});

    const auto out = sut.translate("boc-idr", c.tick("0.000077"), c.now);

    REQUIRE_FALSE(out.has_value());
    CHECK(out.error() == adapter_tick_drop::no_convention);
}

TEST_CASE("a_rate_that_cannot_be_inverted_is_dropped", "[app][adapter_tick_translator]") {
    fx_catalogue c("IDR/CAD");
    adapter_tick_translator sut({c.source}, {c.instrument}, {c.mapping}, idr_rounding());

    const auto out = sut.translate("boc-idr", c.tick("0"), c.now);

    REQUIRE_FALSE(out.has_value());
    CHECK(out.error() == adapter_tick_drop::not_normalisable);
}

TEST_CASE("an_interest_rate_fixing_is_not_turned_by_a_pair_in_its_id",
          "[app][adapter_tick_translator]") {
    // A pair-shaped id on an item that is not an FX fixing leaves the value as published.
    fx_catalogue c("IDR/CAD");
    c.mapping.oresmd_uri = "oresmd://ir/USD?type=fixing&index=ibor&name=SOFR&tenor=1M";
    adapter_tick_translator sut({c.source}, {c.instrument}, {c.mapping}, idr_rounding());

    const auto out = sut.translate("boc-idr", c.tick("4.35"), c.now);

    REQUIRE(out.has_value());
    CHECK(out->tick.value == "4.35");
}

TEST_CASE("a_live_and_a_simulated_source_take_the_same_path", "[app][adapter_tick_translator]") {
    catalogue c;
    auto sut = c.translator();

    const auto live = sut.translate("bloomberg-live", c.tick(), c.now);
    const auto simulated = sut.translate("bloomberg-sim", c.tick(), c.now);

    REQUIRE(live.has_value());
    REQUIRE(simulated.has_value());
    CHECK(live->tick.oresmd_uri == simulated->tick.oresmd_uri);
    CHECK(live->tick.value == simulated->tick.value);
    CHECK(live->tick.observation_time == simulated->tick.observation_time);
    CHECK(live->provider_code == simulated->provider_code);
    CHECK(live->feed_id != simulated->feed_id);
}

TEST_CASE("a_tick_with_no_vendor_instrument_is_unmapped", "[app][adapter_tick_translator]") {
    catalogue c;
    auto sut = c.translator();

    auto unknown_id = c.tick();
    unknown_id.external_id = "GBPUSD Curncy";
    auto unknown_field = c.tick();
    unknown_field.field = "PX_BID";
    auto unknown_scheme = c.tick();
    unknown_scheme.id_scheme = "ric";

    for (const auto& tick : {unknown_id, unknown_field, unknown_scheme}) {
        const auto out = sut.translate("bloomberg-live", tick, c.now);
        REQUIRE_FALSE(out.has_value());
        CHECK(out.error() == adapter_tick_drop::unmapped);
    }
    CHECK(sut.drops("bloomberg-live", adapter_tick_drop::unmapped) == 3);
}

TEST_CASE("a_tick_of_an_adapter_that_is_no_source_is_unmapped", "[app][adapter_tick_translator]") {
    catalogue c;
    auto sut = c.translator();

    const auto out = sut.translate("nobody", c.tick(), c.now);

    REQUIRE_FALSE(out.has_value());
    CHECK(out.error() == adapter_tick_drop::unmapped);
}

TEST_CASE("a_mapping_that_does_not_hold_now_leaves_a_tick_unmapped",
          "[app][adapter_tick_translator]") {
    catalogue c;
    c.mapping.effective_from = c.now + 1h;
    CHECK(c.translator().translate("bloomberg-live", c.tick(), c.now).error() ==
          adapter_tick_drop::unmapped);

    c.mapping.effective_from = c.now - 2h;
    c.mapping.effective_to = c.now - 1h;
    CHECK(c.translator().translate("bloomberg-live", c.tick(), c.now).error() ==
          adapter_tick_drop::unmapped);
}

TEST_CASE("the_newest_mapping_that_holds_names_the_item", "[app][adapter_tick_translator]") {
    catalogue c;
    auto newer = c.mapping;
    newer.id = boost::uuids::random_generator{}();
    newer.oresmd_uri = "oresmd://fx/EUR?type=quote&instrument=fx_spot&quote=rate&ccy=CHF";
    newer.effective_from = c.now - 1h;
    adapter_tick_translator sut({c.live}, {c.instrument}, {c.mapping, newer}, {});

    const auto out = sut.translate("bloomberg-live", c.tick(), c.now);

    REQUIRE(out.has_value());
    CHECK(out->tick.oresmd_uri == newer.oresmd_uri);
}

TEST_CASE("a_value_that_is_not_a_number_is_dropped", "[app][adapter_tick_translator]") {
    catalogue c;
    auto sut = c.translator();

    for (const auto* value : {"abc", "", "nan", "inf", "1.0.2"}) {
        CAPTURE(value);
        const auto out = sut.translate("bloomberg-live", c.tick(value), c.now);
        REQUIRE_FALSE(out.has_value());
        CHECK(out.error() == adapter_tick_drop::not_a_number);
    }
}

TEST_CASE("a_value_outside_the_bounds_is_dropped", "[app][adapter_tick_translator]") {
    catalogue c;
    auto sut = c.translator();

    const auto out = sut.translate("bloomberg-live", c.tick("1e13"), c.now);

    REQUIRE_FALSE(out.has_value());
    CHECK(out.error() == adapter_tick_drop::out_of_range);
}

TEST_CASE("a_tick_older_than_the_age_limit_is_stale", "[app][adapter_tick_translator]") {
    catalogue c;
    auto sut = c.translator();

    auto old = c.tick();
    old.vendor_time = c.now - 6s;
    const auto out = sut.translate("bloomberg-live", old, c.now);

    REQUIRE_FALSE(out.has_value());
    CHECK(out.error() == adapter_tick_drop::stale);
}

TEST_CASE("a_fixing_older_than_the_age_limit_is_kept_and_a_quote_is_not",
          "[app][adapter_tick_translator]") {
    catalogue quote;
    catalogue fixing;
    fixing.mapping.oresmd_uri = ecb_eur_usd_fixing;
    auto quotes = quote.translator();
    auto fixings = fixing.translator();
    auto old_quote = quote.tick();
    old_quote.vendor_time = quote.now - 48h;
    auto old_fixing = fixing.tick();
    old_fixing.vendor_time = fixing.now - 48h;

    const auto dropped = quotes.translate("bloomberg-live", old_quote, quote.now);
    const auto kept = fixings.translate("bloomberg-live", old_fixing, fixing.now);

    REQUIRE_FALSE(dropped.has_value());
    CHECK(dropped.error() == adapter_tick_drop::stale);
    REQUIRE(kept.has_value());
    CHECK(kept->kind == tick_class::fixing);
    CHECK(kept->tick.oresmd_uri == ecb_eur_usd_fixing);
}

TEST_CASE("a_quote_is_of_the_quote_class", "[app][adapter_tick_translator]") {
    catalogue c;
    auto sut = c.translator();

    const auto out = sut.translate("bloomberg-live", c.tick(), c.now);

    REQUIRE(out.has_value());
    CHECK(out->kind == tick_class::quote);
}

TEST_CASE("a_backfill_of_fixings_passes_in_any_order_and_a_correction_passes_after_it",
          "[app][adapter_tick_translator]") {
    catalogue c;
    c.mapping.oresmd_uri = ecb_eur_usd_fixing;
    c.mapping.effective_from = c.now - 24h * 30;
    auto sut = c.translator();

    for (const int day : {1, 10, 5, 2, 9, 3, 8, 4, 7, 6}) {
        auto t = c.tick();
        t.vendor_time = c.now - 24h * day;
        const auto out = sut.translate("bloomberg-live", t, c.now);
        REQUIRE(out.has_value());
        CHECK(out->kind == tick_class::fixing);
    }
    auto correction = c.tick("1.0901");
    correction.vendor_time = c.now - 24h * 7;
    CHECK(sut.translate("bloomberg-live", correction, c.now).has_value());
}

TEST_CASE("the_limits_an_adapter_reads_are_the_limits_the_service_applies",
          "[app][adapter_tick_translator]") {
    // The simulator injects its faults from these limits, so a tick one step beyond them is
    // dropped for exactly the reason the fault is meant to show.
    using ores::marketdata::domain::adapter_limits;
    catalogue c;
    auto sut = c.translator();

    const auto beyond_range = sut.translate(
        "bloomberg-live", c.tick(std::to_string(adapter_limits::max_abs_value * 10)), c.now);
    REQUIRE_FALSE(beyond_range.has_value());
    CHECK(beyond_range.error() == adapter_tick_drop::out_of_range);

    auto delayed = c.tick();
    delayed.vendor_time = c.now - adapter_limits::max_tick_age - 1ms;
    const auto beyond_age = sut.translate("bloomberg-live", delayed, c.now);
    REQUIRE_FALSE(beyond_age.has_value());
    CHECK(beyond_age.error() == adapter_tick_drop::stale);
}

TEST_CASE("an_end_of_day_quote_stays_current_until_its_source_would_send_the_next",
          "[app][adapter_tick_translator]") {
    using ores::marketdata::domain::adapter_limits;
    catalogue c;
    c.simulated.service = "end_of_day";
    auto sut = c.translator();

    auto last_close = c.tick();
    last_close.vendor_time = c.now - 64h;
    const auto out = sut.translate("bloomberg-sim", last_close, c.now);
    REQUIRE(out.has_value());
    CHECK(out->tick.observation_time == c.now - 64h);

    auto long_gone = c.tick();
    long_gone.vendor_time = c.now - adapter_limits::max_end_of_day_age - 1ms;
    const auto dropped = sut.translate("bloomberg-sim", long_gone, c.now);
    REQUIRE_FALSE(dropped.has_value());
    CHECK(dropped.error() == adapter_tick_drop::stale);

    auto live = c.tick();
    live.vendor_time = c.now - 64h;
    const auto live_out = sut.translate("bloomberg-live", live, c.now);
    REQUIRE_FALSE(live_out.has_value());
    CHECK(live_out.error() == adapter_tick_drop::stale);

    CHECK(sut.max_quote_age("bloomberg-sim") == adapter_limits::max_end_of_day_age);
    CHECK(sut.max_quote_age("bloomberg-live") == adapter_limits::max_tick_age);
    CHECK(sut.max_quote_age("unknown") == adapter_limits::max_tick_age);
}

TEST_CASE("a_tick_before_the_newest_stored_one_is_out_of_order", "[app][adapter_tick_translator]") {
    catalogue c;
    auto sut = c.translator();

    auto later = c.tick();
    later.vendor_time = c.now - 1s;
    auto earlier = c.tick();
    earlier.vendor_time = c.now - 2s;
    auto same = c.tick();
    same.vendor_time = c.now - 1s;

    REQUIRE(sut.translate("bloomberg-live", later, c.now).has_value());
    const auto out = sut.translate("bloomberg-live", earlier, c.now);
    REQUIRE_FALSE(out.has_value());
    CHECK(out.error() == adapter_tick_drop::out_of_order);
    CHECK(sut.translate("bloomberg-live", same, c.now).has_value());
}

TEST_CASE("the_order_of_a_source_does_not_depend_on_another_source",
          "[app][adapter_tick_translator]") {
    catalogue c;
    auto sut = c.translator();

    auto later = c.tick();
    later.vendor_time = c.now - 1s;
    auto earlier = c.tick();
    earlier.vendor_time = c.now - 2s;

    REQUIRE(sut.translate("bloomberg-live", later, c.now).has_value());
    CHECK(sut.translate("bloomberg-sim", earlier, c.now).has_value());
}

TEST_CASE("each_drop_is_counted_for_its_adapter_and_reason", "[app][adapter_tick_translator]") {
    catalogue c;
    auto sut = c.translator();

    (void)sut.translate("bloomberg-live", c.tick("abc"), c.now);
    (void)sut.translate("bloomberg-live", c.tick("abc"), c.now);
    (void)sut.translate("bloomberg-sim", c.tick("1e13"), c.now);

    CHECK(sut.drops("bloomberg-live", adapter_tick_drop::not_a_number) == 2);
    CHECK(sut.drops("bloomberg-live", adapter_tick_drop::out_of_range) == 0);
    CHECK(sut.drops("bloomberg-sim", adapter_tick_drop::out_of_range) == 1);
    CHECK(sut.drops("bloomberg-sim", adapter_tick_drop::not_a_number) == 0);
}
