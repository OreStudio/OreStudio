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
#include "ores.analytics.quant/domain/market_board.hpp"
#include "ores.analytics.quant/service/run_clock.hpp"
#include "ores.analytics.quant/service/run_market.hpp"
#include "ores.marketdata.api/datum/oresmd_uri_codec.hpp"
#include "ores.marketdata.api/messaging/adapter_operation_protocol.hpp"
#include "ores.nats/domain/wire_codec.hpp"
#include "ores.nats/service/client.hpp"
#include "ores.synthetic.api/feeds/cap_floor_vol_surface_feed.hpp"
#include "ores.synthetic.api/feeds/swaption_vol_surface_feed.hpp"
#include "ores.testing/nats_options_helper.hpp"
#include <catch2/catch_test_macros.hpp>
#include <chrono>
#include <cmath>
#include <format>
#include <stdexcept>
#include <string>
#include <thread>
#include <vector>

using namespace ores::analytics::quant::service;
using namespace ores::synthetic::feed;
namespace cap_domain = ores::analytics::quant::domain;

namespace {

const std::string cap_followed_curve = "synthetic.test.ir.yield_curve.sofr.usd";
const std::string cap_index_curve = "synthetic.test.ir.yield_curve.libor.usd.6m";

ores::synthetic::domain::cap_floor_vol_surface_feed cap_feed_row() {
    ores::synthetic::domain::cap_floor_vol_surface_feed row;
    row.index_name = "USD-LIBOR-6M";
    row.currency_code = "USD";
    row.index_tenor = "6M";
    row.rate_computation_period = "6M";
    row.source_name = "synthetic.latent.ir.cap_floor_vol_surface.usd.libor.6m";
    row.ticks_per_hour = 12;
    row.arrival_mode = "periodic";
    row.decay = 1.0;
    row.sensitivity = 1.0;
    row.maturities = "5Y, 1Y";
    row.strikes = "ATM,0.03";
    row.curve_name = cap_followed_curve;
    row.index_curve_name = cap_index_curve;
    return row;
}

ores::synthetic::domain::swaption_vol_surface_feed cap_swaption_row() {
    ores::synthetic::domain::swaption_vol_surface_feed row;
    row.currency_code = "USD";
    row.source_name = "synthetic.latent.ir.swaption_vol_surface.usd";
    row.ticks_per_hour = 12;
    row.arrival_mode = "periodic";
    row.decay = 1.0;
    row.sensitivity = 1.0;
    row.skew_reversion = 3.0;
    row.skew_volatility = 0.6;
    row.curvature_reversion = 3.0;
    row.curvature_volatility = 0.4;
    row.rate_skew_correlation = -0.3;
    row.segment_correlation = 0.9;
    row.variance_reversion = 2.0;
    row.variance_volatility = 0.08;
    row.expiries = "3M,1Y,5Y";
    row.terms = "1Y,10Y";
    row.curve_name = cap_followed_curve;
    return row;
}

const cap_domain::volatility_state cap_followed_rate{.factors = {{{.variance = 1e-4,
                                                                   .long_run_variance = 1e-4,
                                                                   .reversion = 0.5,
                                                                   .volatility_of_variance = 0.6,
                                                                   .correlation = -0.4}}},
                                                     .factor_count = 1,
                                                     .backbone = 0.0,
                                                     .level_reversion = 0.05};

std::vector<cap_domain::curve_point> cap_flat_curve(std::chrono::year_month_day spot, double rate) {
    using namespace std::chrono;
    std::vector<cap_domain::curve_point> curve{{.date = spot, .discount_factor = 1.0}};
    for (int y = 1; y <= 40; ++y)
        curve.push_back({.date = year_month_day{sys_days{spot} + days{365 * y}},
                         .discount_factor = std::exp(-rate * y)});
    return curve;
}

}

TEST_CASE("a cap surface's grid reads its maturities by length and its strikes as listed",
          "[cap_floor_vol_surface_feed]") {
    const auto grid = cap_floor_vol_grid_of(cap_feed_row());
    REQUIRE(grid);
    CHECK(grid->index_years == 0.5);
    CHECK(grid->rate == ores::analytics::quant::math::caplet_rate::term);
    REQUIRE(grid->maturities.size() == 2);
    CHECK(grid->maturities[0].maturity_id == "1Y");
    CHECK(grid->maturities[1].years == 5.0);
    REQUIRE(grid->strikes.size() == 2);
    CHECK_FALSE(grid->strikes[0].rate);
    CHECK(grid->strikes[1].rate == 0.03);

    auto bad = cap_feed_row();
    bad.strikes = "ATM,three";
    CHECK_FALSE(cap_floor_vol_grid_of(bad));
    bad = cap_feed_row();
    bad.maturities = "1Y,12M";
    CHECK_FALSE(cap_floor_vol_grid_of(bad));
    bad = cap_feed_row();
    bad.rate_computation_period = "six months";
    CHECK_FALSE(cap_floor_vol_grid_of(bad));
}

TEST_CASE("an overnight cap's caplets span its rate computation period and its quotes name the "
          "index's day",
          "[cap_floor_vol_surface_feed]") {
    auto row = cap_feed_row();
    row.index_name = "USD-SOFR";
    row.index_tenor = "1D";
    row.rate_computation_period = "3M";
    const auto grid = cap_floor_vol_grid_of(row);
    REQUIRE(grid);
    CHECK(grid->index_years == 0.25);
    CHECK(grid->rate == ores::analytics::quant::math::caplet_rate::compounded_overnight);
    CHECK(cap_floor_quote_uri(
              row, {.maturity_id = "1Y", .years = 1.0}, {.strike_id = "0.03", .rate = 0.03}) ==
          "oresmd://ir/USD?type=quote&instrument=capfloor&quote=rate_nvol&index_name=USD-SOFR"
          "&term=1Y&index_tenor=1D&atm=0&relative=0&strike_level=0.03");
}

TEST_CASE("only an index of one day compounds its fixings; a term index of days fixes once",
          "[cap_floor_vol_surface_feed]") {
    auto row = cap_feed_row();
    row.index_tenor = "7D";
    row.rate_computation_period = "1M";
    const auto grid = cap_floor_vol_grid_of(row);
    REQUIRE(grid);
    CHECK(grid->rate == ores::analytics::quant::math::caplet_rate::term);
}

TEST_CASE("a cap point is named as an ORE CAPFLOOR key names it, and a view in its vendor's "
          "namespace",
          "[cap_floor_vol_surface_feed]") {
    const auto row = cap_feed_row();
    CHECK(cap_floor_quote_uri(row, {.maturity_id = "5Y", .years = 5.0}, {.strike_id = "ATM"}) ==
          "oresmd://ir/USD?type=quote&instrument=capfloor&quote=rate_nvol&index_name=USD-LIBOR-6M"
          "&term=5Y&index_tenor=6M&atm=1&relative=1&strike_level=0");
    CHECK(cap_floor_quote_uri(
              row, {.maturity_id = "1Y", .years = 1.0}, {.strike_id = "0.03", .rate = 0.03}) ==
          "oresmd://ir/USD?type=quote&instrument=capfloor&quote=rate_nvol&index_name=USD-LIBOR-6M"
          "&term=1Y&index_tenor=6M&atm=0&relative=0&strike_level=0.03");
    CHECK(cap_floor_view_name("Bloomberg", "USD-LIBOR-1M") ==
          "synthetic.bloomberg.ir.cap_floor.usd.libor.1m");
}

TEST_CASE("a cap point's URI is the one the market data codec writes for its datum",
          "[cap_floor_vol_surface_feed]") {
    using ores::marketdata::datum::oresmd_uri_codec;
    const auto row = cap_feed_row();
    for (const auto& strike : {cap_strike{.strike_id = "ATM"},
                               cap_strike{.strike_id = "0.03", .rate = 0.03},
                               cap_strike{.strike_id = "0.025", .rate = 0.025}}) {
        const auto uri = cap_floor_quote_uri(row, {.maturity_id = "10Y", .years = 10.0}, strike);
        const auto datum = oresmd_uri_codec::read(uri);
        INFO(uri);
        REQUIRE(datum);
        CHECK(oresmd_uri_codec::write(*datum) == uri);
    }
}

TEST_CASE("a cap surface waits for the swaption state, the curve's state and its index curve, "
          "then quotes its vendors",
          "[cap_floor_vol_surface_feed]") {
    using namespace std::chrono;
    using cap_domain::market_member_kind;
    manual_run_clock clock(system_clock::now());
    run_market market(clock, {}, 7);
    ores::nats::service::client nats(ores::testing::make_nats_options());
    nats.connect();
    REQUIRE(nats.is_connected());

    contributor_noise_profile noisy;
    noisy.noise = 0.0001;
    cap_floor_vol_surface_feed feed(
        nats,
        cap_feed_row().source_name,
        "test.synthetic.cap.market",
        {.config = cap_feed_row(),
         .contributors = {"vendor", "clean"},
         .contributor_profiles = {noisy, {}}},
        7,
        market,
        1.0,
        cap_domain::arrival_spec{.mode = "periodic", .ticks_per_hour = 12.0});
    REQUIRE(feed.series_uris().size() == 2 * 2);
    swaption_vol_surface_feed swaptions(
        nats,
        cap_swaption_row().source_name,
        "test.synthetic.cap.swaption",
        {.config = cap_swaption_row(), .contributors = {"clean"}, .contributor_profiles = {}},
        7,
        market,
        1.0,
        cap_domain::arrival_spec{.mode = "periodic", .ticks_per_hour = 12.0});

    const std::string adapter_subject = "test.synthetic.cap.adapter";
    cap_floor_vol_surface_feed::point_targets targets;
    for (const auto& maturity : {"1Y", "5Y"})
        for (const auto& strike : {"ATM", "0.03"})
            targets.emplace(std::pair{std::string(maturity), std::string(strike)},
                            adapter_target{.id = {.id_scheme = "test_ticker",
                                                  .external_id = std::string(maturity) + strike,
                                                  .field = "BID"},
                                           .subject = adapter_subject,
                                           .faults = {}});
    feed.attach("adapter-vendor", "vendor", std::move(targets));
    auto adapter_ticks = nats.subscribe_buffered(adapter_subject, 16);

    const auto at = system_clock::now();
    CHECK(feed.tick({.elapsed_seconds = 1.0, .observed_at = at, .drivers = {}}) ==
          "no market: latent:" + cap_followed_curve);

    // The swaption surface publishes its shortest tenor once its curve and the curve's state are
    // on the board.
    const year_month_day spot{year{2026}, December, day{10}};
    auto& values = market.values();
    values.publish_curve(values.member_of(market_member_kind::curve, cap_followed_curve),
                         spot,
                         cap_flat_curve(spot, 0.03),
                         at);
    values.publish_volatility_state(
        values.member_of(market_member_kind::volatility_state, cap_followed_curve),
        cap_followed_rate,
        at);
    const std::vector<double> swaption_drivers(2 * (3 + 2), 0.0);
    REQUIRE(swaptions.tick({.elapsed_seconds = 1.0, .observed_at = at, .drivers = swaption_drivers})
                .ends_with("point(s)"));

    CHECK(feed.tick({.elapsed_seconds = 1.0, .observed_at = at, .drivers = {}}) ==
          "no market: curve:" + cap_index_curve);
    values.publish_curve(values.member_of(market_member_kind::curve, cap_index_curve),
                         spot,
                         cap_flat_curve(spot, 0.04),
                         at);

    // The clean contributor has no adapter, so only the vendor's four points are sent.
    CHECK(feed.tick({.elapsed_seconds = 1.0, .observed_at = at, .drivers = {}}) == "4 point(s)");
    CHECK(feed.publish_count() == 4);
    for (std::size_t i = 0; i < feed.emitter().points_per_contributor(); ++i)
        CHECK(feed.emitter().clean()[i].value_or(0.0) > 0.0);

    for (int i = 0; i < 50 && adapter_ticks.size() < 4; ++i)
        std::this_thread::sleep_for(milliseconds(100));
    const auto quoted = adapter_ticks.snapshot();
    REQUIRE(quoted.size() == 4);
    for (const auto& message : quoted) {
        const auto tick =
            ores::nats::default_wire_codec().decode<ores::marketdata::messaging::adapter_tick>(
                message.data);
        REQUIRE(tick);
        CHECK(tick->id_scheme == "test_ticker");
    }

    feed.detach("adapter-vendor");
    CHECK(feed.tick({.elapsed_seconds = 1.0, .observed_at = at + seconds(1), .drivers = {}}) ==
          "0 point(s)");
}

TEST_CASE("a cap feed with no contributor or a grid that does not read does not build",
          "[cap_floor_vol_surface_feed]") {
    using namespace std::chrono;
    manual_run_clock clock(system_clock::now());
    run_market market(clock, {}, 7);
    ores::nats::service::client nats(ores::testing::make_nats_options());
    const cap_domain::arrival_spec arrival{.mode = "periodic", .ticks_per_hour = 12.0};
    CHECK_THROWS_AS(cap_floor_vol_surface_feed(
                        nats, "x", "y", {.config = cap_feed_row()}, 7, market, 1.0, arrival),
                    std::invalid_argument);
    auto bad = cap_feed_row();
    bad.maturities = "";
    CHECK_THROWS_AS(
        cap_floor_vol_surface_feed(
            nats, "x", "y", {.config = bad, .contributors = {"clean"}}, 7, market, 1.0, arrival),
        std::invalid_argument);
}
