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
#include "ores.analytics.quant/domain/market_board.hpp"
#include "ores.analytics.quant/service/run_clock.hpp"
#include "ores.analytics.quant/service/run_market.hpp"
#include "ores.marketdata.api/messaging/adapter_operation_protocol.hpp"
#include "ores.nats/domain/wire_codec.hpp"
#include "ores.nats/service/client.hpp"
#include "ores.synthetic.api/feeds/derived_ir_vol.hpp"
#include "ores.synthetic.api/feeds/swaption_vol_surface_feed.hpp"
#include "ores.testing/nats_options_helper.hpp"
#include <algorithm>
#include <catch2/catch_approx.hpp>
#include <catch2/catch_test_macros.hpp>
#include <chrono>
#include <cmath>
#include <format>
#include <memory>
#include <stdexcept>
#include <string>
#include <thread>
#include <vector>

using namespace ores::analytics::quant::service;
using namespace ores::synthetic::feed;
namespace qdomain = ores::analytics::quant::domain;

namespace {

const std::string followed_curve_name = "synthetic.test.ir.yield_curve.sofr.usd";

ores::synthetic::domain::swaption_vol_surface_feed swaption_feed_row() {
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
    row.noise_scale = 0.1;
    row.expiries = "5Y, 1Y";
    row.terms = "10Y,2Y";
    row.curve_name = followed_curve_name;
    return row;
}

/// A Hull-White short rate whose variance has a factor that skews and curves its smile.
const qdomain::volatility_state followed_curve_rate{.factors = {{{.variance = 1e-4,
                                                                  .long_run_variance = 1e-4,
                                                                  .reversion = 0.5,
                                                                  .volatility_of_variance = 0.6,
                                                                  .correlation = -0.4}}},
                                                    .factor_count = 1,
                                                    .backbone = 0.0,
                                                    .level_reversion = 0.05};

struct swaption_diagnostics final : node_journal {
    void say(const std::string&, std::string_view, const std::string&) override {}
    void raise(const std::string& node, const std::string& message) override {
        raised.push_back(node + "|" + message);
    }
    void clear(const std::string& node) override {
        cleared.push_back(node);
    }
    std::vector<std::string> raised;
    std::vector<std::string> cleared;
};

struct swaption_samples final : latent_watch {
    bool due(const std::string&, std::chrono::system_clock::time_point) override {
        return true;
    }
    void observe(latent_sample sample) override {
        samples.push_back(std::move(sample));
    }
    std::vector<latent_sample> samples;
};

}

TEST_CASE("a swaption surface's grid is its lists sorted by length",
          "[swaption_vol_surface_feed]") {
    const auto grid = swaption_vol_grid_of(swaption_feed_row());
    REQUIRE(grid);
    REQUIRE(grid->expiries.size() == 2);
    CHECK(grid->expiries[0].expiry_id == "1Y");
    CHECK(grid->expiries[1].years == Catch::Approx(5.0));
    REQUIRE(grid->terms.size() == 2);
    CHECK(grid->terms[0].term_id == "2Y");
    CHECK(swaption_vol_driver_count(*grid) == 2 * (2 + 2));

    auto row = swaption_feed_row();
    row.expiries = "";
    CHECK_FALSE(swaption_vol_grid_of(row));
    row = swaption_feed_row();
    row.terms = "2Y,ten years";
    CHECK_FALSE(swaption_vol_grid_of(row));
    row = swaption_feed_row();
    row.expiries = "12M,1Y";
    CHECK_FALSE(swaption_vol_grid_of(row));
}

TEST_CASE("a noise profile carried into normal volatility scales its levels only",
          "[swaption_vol_surface_feed]") {
    contributor_noise_profile profile;
    profile.noise = 0.002;
    profile.wing_widening = 1.2;
    profile.expiry_widening = 0.5;
    profile.quote_step = 0.0005;
    profile.missing_probability = 0.03;
    profile.outlier_size = 0.01;
    profile.bias = -0.0005;
    const auto scaled = scale_noise_profile(profile, 0.1);
    CHECK(scaled.noise == Catch::Approx(0.0002));
    CHECK(scaled.quote_step == Catch::Approx(0.00005));
    CHECK(scaled.outlier_size == Catch::Approx(0.001));
    CHECK(scaled.bias == Catch::Approx(-0.00005));
    CHECK(scaled.wing_widening == profile.wing_widening);
    CHECK(scaled.expiry_widening == profile.expiry_widening);
    CHECK(scaled.missing_probability == profile.missing_probability);
}

TEST_CASE("a row's emitter scales each contributor's noise and refuses a short profile list",
          "[swaption_vol_surface_feed]") {
    swaption_vol_surface_feed_build_input input{.config = swaption_feed_row(),
                                                .contributors = {"vendor", "clean"},
                                                .contributor_profiles = {}};
    const auto clean = make_swaption_vol_surface_emitter(input, 7, followed_curve_rate);
    REQUIRE(clean);
    CHECK(clean->points_per_contributor() == 2 * 2 * derived_ir_strike_levels.size());

    contributor_noise_profile noisy;
    noisy.noise = 0.002;
    input.contributor_profiles = {noisy};
    CHECK_FALSE(make_swaption_vol_surface_emitter(input, 7, followed_curve_rate));
}

TEST_CASE("a vendor view of a swaption surface is named in the vendor's namespace",
          "[swaption_vol_surface_feed]") {
    CHECK(swaption_view_name("Bloomberg", "USD") == "synthetic.bloomberg.ir.swaption.usd");
}

TEST_CASE("a swaption feed whose profiles do not match its contributors does not build",
          "[swaption_vol_surface_feed]") {
    using namespace std::chrono;
    manual_run_clock clock(system_clock::now());
    run_market market(clock, {}, 7);
    ores::nats::service::client nats(ores::testing::make_nats_options());
    CHECK_THROWS_AS(swaption_vol_surface_feed(
                        nats,
                        "synthetic.latent.ir.swaption_vol_surface.usd",
                        "test.synthetic.swaption.mismatch",
                        {.config = swaption_feed_row(),
                         .contributors = {"vendor", "clean"},
                         .contributor_profiles = {contributor_noise_profile{}}},
                        7,
                        market,
                        1.0,
                        qdomain::arrival_spec{.mode = "periodic", .ticks_per_hour = 12.0}),
                    std::invalid_argument);
}

TEST_CASE("a swaption surface waits for its curve and its curve's state, then quotes its vendors",
          "[swaption_vol_surface_feed]") {
    using namespace std::chrono;
    using qdomain::market_member_kind;
    manual_run_clock clock(system_clock::now());
    run_market market(clock, {}, 7);
    ores::nats::service::client nats(ores::testing::make_nats_options());
    nats.connect();
    REQUIRE(nats.is_connected());

    contributor_noise_profile noisy;
    noisy.noise = 0.002;
    swaption_vol_surface_feed feed(
        nats,
        "synthetic.latent.ir.swaption_vol_surface.usd",
        "test.synthetic.swaption.market",
        {.config = swaption_feed_row(),
         .contributors = {"vendor", "clean"},
         .contributor_profiles = {noisy, {}}},
        7,
        market,
        1.0,
        qdomain::arrival_spec{.mode = "periodic", .ticks_per_hour = 12.0});
    REQUIRE(feed.series_uris().size() == 2 * 2 * derived_ir_strike_levels.size());
    CHECK(feed.series_uris().front() ==
          derived_ir_quote_uri({.ccy = "USD", .expiry = "1Y", .term = "2Y", .strike = "-2"}));

    const std::string adapter_subject = "test.synthetic.swaption.adapter";
    swaption_vol_surface_feed::point_targets targets;
    for (const auto& term : {"2Y", "10Y"})
        for (const auto& expiry : {"1Y", "5Y"})
            for (const auto level : derived_ir_strike_levels)
                targets.emplace(
                    std::tuple{std::string(term), std::string(expiry), std::string(level)},
                    adapter_target{
                        .id = {.id_scheme = "test_ticker",
                               .external_id = std::string(expiry) + term + std::string(level),
                               .field = "BID"},
                        .subject = adapter_subject,
                        .faults = {}});
    feed.attach("adapter-vendor", "vendor", std::move(targets));
    auto adapter_ticks = nats.subscribe_buffered(adapter_subject, 64);

    const auto said = std::make_shared<swaption_diagnostics>();
    feed.set_journal(said);
    const auto watch = std::make_shared<swaption_samples>();
    feed.set_watch(watch);

    const auto at = system_clock::now();
    const std::vector<double> drivers(8, 0.0);
    CHECK(feed.tick({.elapsed_seconds = 1.0, .observed_at = at, .drivers = {}}) ==
          "no market: 0 of 8 driver(s)");
    CHECK(feed.tick({.elapsed_seconds = 1.0, .observed_at = at, .drivers = drivers}) ==
          "no market: curve:" + followed_curve_name);
    CHECK_FALSE(feed.emitter());

    // A flat curve forty years long, past the longest swap the surface prices.
    const year_month_day spot_date{year{2026}, December, day{10}};
    std::vector<qdomain::curve_point> curve{{.date = spot_date, .discount_factor = 1.0}};
    for (int y = 1; y <= 40; ++y)
        curve.push_back({.date = year_month_day{sys_days{spot_date} + days{365 * y}},
                         .discount_factor = std::exp(-0.03 * y)});
    auto& values = market.values();
    values.publish_curve(
        values.member_of(market_member_kind::curve, followed_curve_name), spot_date, curve, at);
    CHECK(feed.tick({.elapsed_seconds = 1.0, .observed_at = at, .drivers = drivers}) ==
          "no market: volatility:" + followed_curve_name);

    values.publish_volatility_state(
        values.member_of(market_member_kind::volatility_state, followed_curve_name),
        followed_curve_rate,
        at);
    const auto per_contributor = 2 * 2 * derived_ir_strike_levels.size();
    // The clean contributor has no adapter, so only the vendor's points are sent.
    CHECK(feed.tick({.elapsed_seconds = 1.0, .observed_at = at, .drivers = drivers}) ==
          std::format("{} point(s)", per_contributor));
    REQUIRE(feed.emitter());
    CHECK(said->cleared ==
          std::vector<std::string>{"synthetic.latent.ir.swaption_vol_surface.usd"});
    REQUIRE(said->raised.size() == 3);

    REQUIRE_FALSE(watch->samples.empty());
    const auto& sample = watch->samples.back();
    CHECK(sample.refusal.empty());
    CHECK(sample.values.size() == 4);
    REQUIRE(sample.views.size() == 1);
    CHECK(sample.views.front().name == "vendor");
    CHECK(sample.views.front().delivered == per_contributor);
    // The law states every tenor's expiries, each under its tenor, and reads the followed curve.
    REQUIRE(sample.law);
    CHECK(sample.law->underlying == swaption_feed_row().curve_name);
    REQUIRE(sample.law->expiries.size() == 4);
    CHECK(sample.law->expiries.front().expiry_id == "2Y 1Y");
    CHECK(sample.law->expiries.back().expiry_id == "10Y 5Y");
    CHECK(sample.law_values.size() == 4 * sample.law->expiries.size());
    CHECK(sample.law_values.front().label == "law atm 2Y 1Y");
    CHECK(sample.law_values.back().label == "law gap 10Y 5Y");
    CHECK(std::ranges::none_of(sample.shape_faults,
                               [](const auto& fault) { return fault.kind == "calendar"; }));

    for (int i = 0; i < 50 && adapter_ticks.size() < per_contributor; ++i)
        std::this_thread::sleep_for(milliseconds(100));
    const auto quoted = adapter_ticks.snapshot();
    REQUIRE(quoted.size() == per_contributor);
    for (const auto& message : quoted) {
        const auto tick =
            ores::nats::default_wire_codec().decode<ores::marketdata::messaging::adapter_tick>(
                message.data);
        REQUIRE(tick);
        CHECK(tick->id_scheme == "test_ticker");
    }

    feed.detach("adapter-vendor");
    CHECK(feed.tick({.elapsed_seconds = 1.0, .observed_at = at + seconds(1), .drivers = drivers}) ==
          "0 point(s)");
}

TEST_CASE("a surface whose longest swap outlasts its curve quotes on the curve held flat",
          "[swaption_vol_surface_feed]") {
    using namespace std::chrono;
    using qdomain::market_member_kind;
    manual_run_clock clock(system_clock::now());
    run_market market(clock, {}, 7);
    ores::nats::service::client nats(ores::testing::make_nats_options());

    swaption_vol_surface_feed feed(
        nats,
        "synthetic.latent.ir.swaption_vol_surface.usd",
        "test.synthetic.swaption.short",
        {.config = swaption_feed_row(), .contributors = {"clean"}, .contributor_profiles = {}},
        7,
        market,
        1.0,
        qdomain::arrival_spec{.mode = "periodic", .ticks_per_hour = 12.0});

    // Five years of curve: enough for a 1Y into 2Y swap, short of a 5Y into 2Y one, which is
    // priced on the curve held flat past its end.
    const auto at = system_clock::now();
    const year_month_day spot_date{year{2026}, December, day{10}};
    std::vector<qdomain::curve_point> curve{{.date = spot_date, .discount_factor = 1.0}};
    for (int y = 1; y <= 5; ++y)
        curve.push_back({.date = year_month_day{sys_days{spot_date} + days{365 * y}},
                         .discount_factor = std::exp(-0.03 * y)});
    auto& values = market.values();
    values.publish_curve(
        values.member_of(market_member_kind::curve, followed_curve_name), spot_date, curve, at);
    const auto state = values.member_of(market_member_kind::volatility_state, followed_curve_name);
    values.publish_volatility_state(state, followed_curve_rate, at);

    const std::vector<double> drivers(8, 0.0);
    CHECK(feed.tick({.elapsed_seconds = 1.0, .observed_at = at, .drivers = drivers}) ==
          "0 point(s)");
    REQUIRE(feed.emitter());
    const std::vector<double> gaussian(feed.emitter()->clean().begin(),
                                       feed.emitter()->clean().end());

    // A backbone reads every forward, the 5Yx2Y one held flat past the curve, and moves the smile
    // it reads; a refused forward would leave the Gaussian surface in place.
    auto with_backbone = followed_curve_rate;
    with_backbone.backbone = 0.5;
    values.publish_volatility_state(state, with_backbone, at + seconds(1));
    const auto quoted =
        feed.tick({.elapsed_seconds = 1.0, .observed_at = at + seconds(1), .drivers = drivers});
    CHECK(quoted == "0 point(s)");
    const auto clean = feed.emitter()->clean();
    REQUIRE(clean.size() == gaussian.size());
    CHECK(std::ranges::all_of(clean, [](double v) { return std::isfinite(v) && v > 0.0; }));
    CHECK_FALSE(std::ranges::equal(clean, gaussian));
}
