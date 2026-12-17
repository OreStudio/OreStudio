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
#include "ores.analytics.quant/service/fx_expiry_dates.hpp"
#include "ores.analytics.quant/service/latent_surface_start.hpp"
#include "ores.analytics.quant/service/run_clock.hpp"
#include "ores.analytics.quant/service/run_market.hpp"
#include "ores.marketdata.api/messaging/adapter_operation_protocol.hpp"
#include "ores.marketdata.api/messaging/operations_protocol.hpp"
#include "ores.nats/service/client.hpp"
#include "ores.synthetic.api/feeds/fx_vol_surface_feed.hpp"
#include "ores.testing/nats_options_helper.hpp"
#include <catch2/catch_approx.hpp>
#include <catch2/catch_test_macros.hpp>
#include <chrono>
#include <cmath>
#include <cstddef>
#include <cstdint>
#include <memory>
#include <set>
#include <string>
#include <thread>
#include <utility>
#include <vector>

using namespace ores::analytics::quant::math;
using namespace ores::analytics::quant::service;
using namespace ores::synthetic::feed;

namespace {

const fx_market feed_eur_usd{
    .spot = 1.0842, .domestic_discount = 0.9752, .foreign_discount = 0.9851};
ores::refdata::domain::fx_option_convention feed_convention() {
    ores::refdata::domain::fx_option_convention c;
    c.id = "EUR-USD-FXOPTION";
    c.atm_type = "AtmDeltaNeutral";
    c.delta_type = "Spot";
    c.risk_reversal_in_favor_of = "Call";
    c.butterfly_style = "Smile";
    return c;
}

ores::synthetic::domain::fx_vol_surface_feed feed_row() {
    ores::synthetic::domain::fx_vol_surface_feed row;
    row.source_name = "synthetic.fx_vol.eurusd";
    row.base_currency_code = "EUR";
    row.quote_currency_code = "USD";
    row.base_curve_name = "synthetic.test.ir.yield_curve.ois.eur";
    row.quote_curve_name = "synthetic.test.ir.yield_curve.ois.usd";
    row.ticks_per_hour = 12;
    row.arrival_mode = "periodic";
    row.sensitivity = 1.0;
    row.skew_reversion = 3.0;
    row.skew_volatility = 0.6;
    row.curvature_reversion = 3.0;
    row.curvature_volatility = 0.4;
    row.spot_skew_correlation = -0.4;
    row.segment_correlation = 0.9;
    row.start_skew = -0.1;
    row.start_curvature = 0.8;
    return row;
}

ores::synthetic::domain::fx_vol_surface_feed_expiry feed_expiry(std::string tenor, double atm_vol) {
    ores::synthetic::domain::fx_vol_surface_feed_expiry row;
    row.tenor = std::move(tenor);
    row.atm_vol = atm_vol;
    row.variance_reversion = 2.0;
    row.variance_volatility = 0.08;
    return row;
}

/// The markets a surface's step reads, one for each expiry it quotes.
std::vector<ores::analytics::quant::math::fx_market>
feed_markets(std::size_t expiries, ores::analytics::quant::math::fx_market market = feed_eur_usd) {
    return std::vector<ores::analytics::quant::math::fx_market>(expiries, market);
}

/// The pair's rule: weekends closed, no dated holidays, so a tenor that lands on one moves.
fx_expiry_date_rule feed_rule() {
    return fx_expiry_date_rule(
        ores::analytics::quant::domain::business_day_convention::following,
        false,
        0,
        ores::analytics::quant::domain::business_day_calendar_set::weekends_only());
}

fx_vol_surface_feed_build_input feed_input() {
    fx_vol_surface_feed_build_input in;
    in.config = feed_row();
    in.spot_source_name = "synthetic.test.spot.eurusd";
    // Given out of order, so the maker's own ordering is what the test sees.
    in.expiries = {feed_expiry("6M", 0.075), feed_expiry("1M", 0.070), feed_expiry("3M", 0.0725)};
    in.contributors = {"reference"};
    in.convention = feed_convention();
    in.deltas = {0.25, 0.10};
    in.expiry_rule = feed_rule();
    return in;
}

}

TEST_CASE("a surface with no expiry date rule refuses to date an expiry", "[fx_vol_surface_feed]") {
    // A rule the registry never read names no calendar, and the arithmetic refuses rather than
    // treat an unread calendar as one closed only at weekends. The surface says so instead of
    // quoting on a date nobody chose.
    const std::chrono::year_month_day spot_date{
        std::chrono::year{2026}, std::chrono::November, std::chrono::day{16}};
    const std::vector<fx_curve_point> curve{{.date = spot_date, .discount_factor = 1.0}};
    const fx_vol_market_inputs in{
        .spot = feed_eur_usd, .base = curve, .quote = curve, .spot_date = spot_date};
    const std::vector<ores::analytics::quant::domain::date_period> periods{
        {.unit = ores::analytics::quant::domain::period_unit::month, .multiplier = 1}};

    std::vector<fx_market> markets;
    const auto built = fx_vol_expiry_markets(in, periods, fx_expiry_date_rule{}, markets);
    REQUIRE_FALSE(built);
    CHECK(built.error().contains("no calendar"));
    CHECK(markets.empty());
}

TEST_CASE("a feed row makes an emitter that starts where the row says", "[fx_vol_surface_feed]") {
    const auto in = feed_input();
    auto emitter = make_fx_vol_surface_emitter(in, 99);
    REQUIRE(emitter);

    // The expiries come back in year fraction order, whatever order the rows were in.
    const auto& surface = emitter->surface();
    REQUIRE(surface.expiries.size() == 3);
    CHECK(surface.expiries[0].expiry_id == "1M");
    CHECK(surface.expiries[1].expiry_id == "3M");
    CHECK(surface.expiries[2].expiry_id == "6M");
    for (const auto& e : surface.expiries) {
        CHECK(e.slice.rho == Catch::Approx(-0.1));
        CHECK(e.slice.psi == Catch::Approx(0.8 * std::sqrt(e.slice.theta)));
    }

    // One normal for each segment, the skew and the curvature.
    CHECK(emitter->points_per_contributor() == 15);
    std::vector<double> drivers(5, 0.0);
    const auto points = emitter->step(drivers, feed_markets(3));
    REQUIRE(points.size() == 15);
    // No driver, so the surface steps nowhere: the 1M point is the row's own 7%, less the
    // delta-neutral adjustment a skew makes.
    REQUIRE(points[0].value);
    CHECK(*points[0].value == Catch::Approx(0.070).margin(1e-3));
}

TEST_CASE("a feed row fills every part of the latent surface contract", "[fx_vol_surface_feed]") {
    const auto in = feed_input();
    const auto spec = fx_vol_latent_surface(in, 99);
    REQUIRE(spec);

    // The underlying is the spot, which anchors the shocks, then the curves its forward reads.
    REQUIRE(spec->underlying.size() == 3);
    CHECK(spec->underlying[0] == "synthetic.test.spot.eurusd");
    CHECK(spec->underlying[1] == "synthetic.test.ir.yield_curve.ois.eur");
    CHECK(spec->underlying[2] == "synthetic.test.ir.yield_curve.ois.usd");
    // The law, an eSSVI slice per expiry in year fraction order: the row's ATM total variance,
    // and its skew and curvature, psi being the curvature times the root of theta.
    REQUIRE(spec->law.expiries.size() == 3);
    CHECK(spec->law.expiries[0].expiry_id == "1M");
    const auto& first = spec->law.expiries[0].slice;
    CHECK(first.theta == Catch::Approx(0.070 * 0.070 * spec->law.expiries[0].years));
    CHECK(first.rho == Catch::Approx(-0.1));
    CHECK(first.psi == Catch::Approx(0.8 * std::sqrt(first.theta)));
    // The state processes, one forward variance per segment, with the identity for a matrix.
    CHECK(spec->state.variance_reversion.size() == 3);
    CHECK(spec->state.skew_reversion == Catch::Approx(3.0));
    CHECK(spec->state.correlation.isIdentity());
    // The correlation is the row's loading of the skew on the spot and of neighbouring segments.
    CHECK(spec->correlation.underlying_skew == Catch::Approx(-0.4));
    CHECK(spec->correlation.neighbour == Catch::Approx(0.9));
    REQUIRE(spec->contributors.size() == 1);
    CHECK(spec->contributors[0].source_name == "reference");
}

TEST_CASE("a surface given its spot's volatility state starts where the spot's law puts it",
          "[fx_vol_surface_feed]") {
    const auto in = feed_input();
    const ores::analytics::quant::domain::volatility_state spot{
        .factors = {{{.variance = 0.0144, .long_run_variance = 0.0064, .reversion = 4.0}}},
        .factor_count = 1,
        .skewness = -0.25,
        .excess_kurtosis = 3.0};
    const auto spec = fx_vol_latent_surface(in, 99, spot);
    REQUIRE(spec);

    // The row's ATM volatilities and shape give way to the spot's law; the rest of the
    // contract is the row's.
    REQUIRE(spec->law.expiries.size() == 3);
    for (const auto& expiry : spec->law.expiries) {
        CHECK(expiry.slice.theta ==
              Catch::Approx(ores::analytics::quant::service::forecast_variance(spot, expiry.years) *
                            expiry.years));
        CHECK(expiry.slice.rho < 0.0);
        CHECK(expiry.slice.rho != Catch::Approx(-0.1));
    }
    CHECK(spec->state.skew_reversion == Catch::Approx(3.0));

    // The emitter takes the same start.
    const auto emitter = make_fx_vol_surface_emitter(in, 99, spot);
    REQUIRE(emitter);
    for (std::size_t i = 0; i < spec->law.expiries.size(); ++i)
        CHECK(emitter->surface().expiries[i].slice.rho ==
              Catch::Approx(spec->law.expiries[i].slice.rho));
}

TEST_CASE("a surface states how its law read its spot's state", "[fx_vol_surface_feed]") {
    const auto in = feed_input();
    const ores::analytics::quant::domain::volatility_state spot{
        .factors = {{{.variance = 0.0144,
                      .long_run_variance = 0.0064,
                      .reversion = 4.0,
                      .volatility_of_variance = 0.8,
                      .correlation = -0.5}}},
        .factor_count = 1,
        .skewness = -0.25,
        .excess_kurtosis = 3.0};
    auto emitter = make_fx_vol_surface_emitter(in, 99, spot);
    REQUIRE(emitter);

    // Before its first follow a surface states no law.
    CHECK_FALSE(latent_law_of(*emitter, "synthetic.test.spot.eurusd"));

    REQUIRE(emitter->follow(spot));
    const auto law = latent_law_of(*emitter, "synthetic.test.spot.eurusd");
    REQUIRE(law);
    CHECK(law->underlying == "synthetic.test.spot.eurusd");
    REQUIRE(law->factors.size() == 1);
    CHECK(law->factors.front().volatility_of_variance == 0.8);
    CHECK(law->factors.front().correlation == -0.5);
    CHECK(law->skewness == -0.25);
    REQUIRE(law->expiries.size() == emitter->surface().expiries.size());
    for (std::size_t j = 0; j < law->expiries.size(); ++j) {
        const auto& e = law->expiries[j];
        const auto& target = emitter->law().slices()[j];
        CHECK(e.expiry_id == emitter->surface().expiries[j].expiry_id);
        CHECK(e.atm_volatility ==
              Catch::Approx(
                  std::sqrt(ores::analytics::quant::service::forecast_variance(spot, e.years))));
        CHECK(e.held.theta == target.theta);
        CHECK(e.held.psi == target.psi);
        CHECK(e.quoted.theta == emitter->surface().expiries[j].slice.theta);
        for (const auto& bound : e.held_by)
            CHECK(std::set<std::string>{"gram_charlier",
                                        "curvature_floor",
                                        "rho_bound",
                                        "psi_floor",
                                        "butterfly",
                                        "calendar"}
                      .contains(bound));
    }
    REQUIRE(law->settings.size() == ores::analytics::quant::service::smile_law_settings().size());
    for (const auto& setting : law->settings)
        CHECK_FALSE(setting.set_in.empty());

    // Each expiry keeps four numbers over time, each named as the law's.
    const auto values = latent_law_values(*law);
    CHECK(values.size() == 4 * law->expiries.size());
    for (const auto& value : values) {
        CHECK(value.label.starts_with(law_value_prefix));
        CHECK(std::isfinite(value.value));
    }

    // A state the law cannot read leaves readings of no state, so the surface states no law.
    const ores::analytics::quant::domain::volatility_state unreadable{
        .factors = {{{.variance = 0.0, .long_run_variance = 0.0, .reversion = 4.0}}},
        .factor_count = 1};
    CHECK_FALSE(emitter->follow(unreadable));
    CHECK_FALSE(latent_law_of(*emitter, "synthetic.test.spot.eurusd"));
}

TEST_CASE("a latent surface contract that cannot describe a surface is refused",
          "[fx_vol_surface_feed]") {
    const auto valid = fx_vol_latent_surface(feed_input(), 99);
    REQUIRE(valid);
    CHECK(check_latent_surface(*valid));

    auto unstruck = *valid;
    unstruck.underlying.clear();
    CHECK_FALSE(check_latent_surface(unstruck));

    auto unobserved = *valid;
    unobserved.contributors.clear();
    CHECK_FALSE(check_latent_surface(unobserved));

    auto twice = *valid;
    twice.contributors.push_back(twice.contributors.front());
    const auto refused = check_latent_surface(twice);
    REQUIRE_FALSE(refused);
    CHECK(refused.error() == "The contributor 'reference' observes the surface twice.");

    auto beyond = *valid;
    beyond.correlation.neighbour = 1.5;
    CHECK_FALSE(check_latent_surface(beyond));
}

TEST_CASE("a feed row whose expiries cannot make a surface is refused", "[fx_vol_surface_feed]") {
    // A tenor that does not read.
    auto bad_tenor = feed_input();
    bad_tenor.expiries[0].tenor = "6X";
    CHECK_FALSE(make_fx_vol_surface_emitter(bad_tenor, 1).has_value());

    // A total variance that falls: the later expiry quotes a lower volatility and does
    // not earn back enough from its extra time.
    auto falling = feed_input();
    falling.expiries = {feed_expiry("1M", 0.070), feed_expiry("3M", 0.030)};
    const auto refused = make_fx_vol_surface_emitter(falling, 1);
    REQUIRE_FALSE(refused);
    CHECK(refused.error().find("does not rise") != std::string::npos);

    // A surface with nobody to quote it.
    auto no_one = feed_input();
    no_one.contributors.clear();
    CHECK_FALSE(make_fx_vol_surface_emitter(no_one, 1).has_value());

    // The same contributor twice, and a profile list of another length.
    auto twice = feed_input();
    twice.contributors = {"reference", "reference"};
    CHECK_FALSE(make_fx_vol_surface_emitter(twice, 1).has_value());

    auto mismatched = feed_input();
    mismatched.contributor_profiles = {contributor_noise_profile{}, contributor_noise_profile{}};
    CHECK_FALSE(make_fx_vol_surface_emitter(mismatched, 1).has_value());

    // No delta beyond ATM is a surface nobody can read a risk reversal from.
    auto no_deltas = feed_input();
    no_deltas.deltas.clear();
    CHECK_FALSE(make_fx_vol_surface_emitter(no_deltas, 1).has_value());

    // A convention whose long-term delta type the quant library does not model gives the
    // expiries past its switch no meaning, and the refusal names the first of them.
    auto unread = feed_input();
    unread.convention.switch_tenor = "3M";
    unread.convention.long_term_delta_type = "Forward";
    const auto unreadable = make_fx_vol_surface_emitter(unread, 1);
    REQUIRE_FALSE(unreadable.has_value());
    CHECK(unreadable.error() ==
          "The convention at 3M: the delta type 'Forward' is not Spot, Fwd, PaSpot or PaFwd");
}

TEST_CASE("a surface is quoted against the market a step hands it", "[fx_vol_surface_feed]") {
    auto emitter = make_fx_vol_surface_emitter(feed_input(), 1);
    REQUIRE(emitter);
    std::vector<double> drivers(3 + 2, 0.0);

    // One market for each expiry, and the count is checked rather than assumed.
    const auto one_short = feed_markets(2);
    CHECK_THROWS_AS(emitter->step(drivers, one_short), std::invalid_argument);

    const auto unit = feed_markets(3);
    const fx_market tilted{.spot = 1.0, .domestic_discount = 0.97, .foreign_discount = 0.99};
    const auto moved_market = feed_markets(3, tilted);

    // The step answers a view of the emitter's own points, so the first set is copied before
    // the second step writes over it.
    std::vector<double> flat;
    for (const auto& point : emitter->step(drivers, unit))
        flat.push_back(point.value.value_or(0.0));
    const auto moved = emitter->step(drivers, moved_market);
    REQUIRE(moved.size() == flat.size());
    bool any_differ = false;
    for (std::size_t i = 0; i < moved.size(); ++i) {
        REQUIRE(moved[i].value);
        any_differ = any_differ || std::abs(*moved[i].value - flat[i]) > 1e-6;
    }
    CHECK(any_differ);
}

TEST_CASE("each contributor of a surface is its own stream", "[fx_vol_surface_feed]") {
    auto in = feed_input();
    in.contributors = {"reference", "broker"};
    in.contributor_profiles = {contributor_noise_profile{},
                               contributor_noise_profile{.noise = 0.01}};
    auto emitter = make_fx_vol_surface_emitter(in, 7);
    REQUIRE(emitter);
    CHECK(emitter->contributor_count() == 2);
    std::vector<double> drivers(5, 0.0);
    const auto points = emitter->step(drivers, feed_markets(3));
    REQUIRE(points.size() == 30);

    // The clean contributor is the surface, and the noisy one moves somewhere else.
    bool moved = false;
    for (std::size_t i = 15; i < 30; ++i) {
        REQUIRE(points[i].value);
        if (*points[i].value != *points[i - 15].value)
            moved = true;
    }
    CHECK(moved);
}

// The diagnostics a surface raises and clears, as said.
struct recorded_diagnostics final : ores::synthetic::feed::node_journal {
    void say(const std::string& node, std::string_view, const std::string& message) override {
        said.push_back(node + "|" + message);
    }
    void raise(const std::string& node, const std::string& message) override {
        raised.push_back(node + "|" + message);
    }
    void clear(const std::string& node) override {
        cleared.push_back(node);
    }
    std::vector<std::string> said;
    std::vector<std::string> raised;
    std::vector<std::string> cleared;
};

// Every sample a surface states of itself.
struct recorded_samples final : ores::synthetic::feed::latent_watch {
    bool due(const std::string&, std::chrono::system_clock::time_point) override {
        return true;
    }
    void observe(ores::synthetic::feed::latent_sample sample) override {
        samples.push_back(std::move(sample));
    }
    std::vector<ores::synthetic::feed::latent_sample> samples;
};

TEST_CASE("a tick whose run has not published what the surface reads says which and sends nothing",
          "[fx_vol_surface_feed]") {
    // The gates are the sentences an operator greps for, so they are asserted through the tick
    // that logs them. Every one of them answers before the publish, so this test needs no broker.
    ores::analytics::quant::service::manual_run_clock clock(std::chrono::system_clock::now());
    ores::analytics::quant::service::run_market market(clock, {}, 7);
    ores::nats::service::client nats(ores::testing::make_nats_options());
    fx_vol_surface_feed feed(
        nats,
        "synthetic.fx_vol.eurusd",
        "synthetic.fx_vol.eurusd.market",
        feed_input(),
        7,
        market,
        1.0,
        ores::analytics::quant::domain::arrival_spec{.mode = "periodic", .ticks_per_hour = 1.0});
    // Three forward variances and the skew and the curvature: the count the run drives it with.
    const std::vector<double> drivers(5, 0.0);
    const auto at = std::chrono::system_clock::time_point{};
    const auto tick = [&] {
        return feed.tick({.elapsed_seconds = 1.0, .observed_at = at, .drivers = drivers});
    };
    const auto said = std::make_shared<recorded_diagnostics>();
    feed.set_journal(said);

    CHECK(tick() ==
          "no market: curve:" + curve_member_code("synthetic.test.ir.yield_curve.ois.eur"));
    CHECK(tick() ==
          "no market: curve:" + curve_member_code("synthetic.test.ir.yield_curve.ois.eur"));
    CHECK(feed.publish_count() == 0);
    // A reason that does not change is raised once, under the surface's name.
    REQUIRE(said->raised.size() == 1);
    CHECK(said->raised.front() == "synthetic.fx_vol.eurusd|no market: curve:" +
                                      curve_member_code("synthetic.test.ir.yield_curve.ois.eur"));

    // The gate refuses before it reads a curve, so two stated points are all these need.
    const auto flat = [](double factor) {
        return std::vector<ores::analytics::quant::domain::curve_point>{
            {.date = std::chrono::year_month_day{}, .discount_factor = 1.0},
            {.date = std::chrono::year_month_day{}, .discount_factor = factor}};
    };
    const auto eur =
        market.values().member_of(ores::analytics::quant::domain::market_member_kind::curve,
                                  curve_member_code("synthetic.test.ir.yield_curve.ois.eur"));
    market.values().publish_curve(eur, std::chrono::year_month_day{}, flat(0.97), at);
    CHECK(tick() ==
          "no market: curve:" + curve_member_code("synthetic.test.ir.yield_curve.ois.usd"));
    CHECK(feed.publish_count() == 0);

    const auto usd_id =
        market.values().member_of(ores::analytics::quant::domain::market_member_kind::curve,
                                  curve_member_code("synthetic.test.ir.yield_curve.ois.usd"));
    market.values().publish_curve(usd_id, std::chrono::year_month_day{}, flat(0.99), at);
    CHECK(tick() == "no market: spot:synthetic.test.spot.eurusd");
    CHECK(feed.publish_count() == 0);
    CHECK(said->raised.size() == 3);
    CHECK(said->cleared.empty());

    // With all three published the gate stops refusing, so the next thing a tick would do is
    // send; the board read is what a test can follow without a broker, and the round trip does.
    const auto spot = market.values().member_of(
        ores::analytics::quant::domain::market_member_kind::spot, "synthetic.test.spot.eurusd");
    market.values().publish_spot(spot, 1.0842, at);
    const auto inputs = fx_vol_board_inputs(market.values(), eur, usd_id, spot);
    REQUIRE(inputs);
    CHECK(inputs->spot.spot == 1.0842);
}

TEST_CASE("a contributor no adapter serves quotes nothing while the vendors quote theirs",
          "[fx_vol_surface_feed]") {
    using namespace std::chrono;
    using ores::analytics::quant::domain::market_member_kind;
    manual_run_clock clock(system_clock::now());
    run_market market(clock, {}, 7);
    ores::nats::service::client nats(ores::testing::make_nats_options());
    nats.connect();
    REQUIRE(nats.is_connected());

    auto input = feed_input();
    input.contributors = {"vendor", "clean"};
    const std::string market_subject = "test.synthetic.fx_vol.clean.market";
    const std::string adapter_subject = "test.synthetic.fx_vol.clean.adapter";
    fx_vol_surface_feed feed(
        nats,
        "synthetic.fx_vol.eurusd",
        market_subject,
        input,
        7,
        market,
        1.0,
        ores::analytics::quant::domain::arrival_spec{.mode = "periodic", .ticks_per_hour = 1.0});

    // The vendor's adapter is given every point the surface quotes, under an id of its own.
    const auto emitter = make_fx_vol_surface_emitter(input, 7);
    REQUIRE(emitter);
    const auto per_contributor = emitter->points_per_contributor();
    REQUIRE(per_contributor == 15);
    fx_vol_surface_feed::point_targets targets;
    for (std::size_t i = 0; i < per_contributor; ++i) {
        const auto& point = emitter->points()[i];
        targets.emplace(std::pair{point.expiry_id, point.label},
                        adapter_target{.id = {.id_scheme = "test_ticker",
                                              .external_id = point.expiry_id + point.label,
                                              .field = "BID"},
                                       .subject = adapter_subject,
                                       .faults = {}});
    }
    feed.attach("adapter-vendor", "vendor", std::move(targets));

    auto market_ticks = nats.subscribe_buffered(market_subject, 64);
    auto adapter_ticks = nats.subscribe_buffered(adapter_subject, 64);

    // Flat curves a year long and the spot: what the surface strikes every expiry against.
    const year_month_day spot_date{year{2026}, November, day{16}};
    const auto flat = [&](double rate) {
        return std::vector<ores::analytics::quant::domain::curve_point>{
            {.date = spot_date, .discount_factor = 1.0},
            {.date = year_month_day{sys_days{spot_date} + days{365}},
             .discount_factor = std::exp(-rate)}};
    };
    const auto at = system_clock::now();
    const auto eur = market.values().member_of(
        market_member_kind::curve, curve_member_code("synthetic.test.ir.yield_curve.ois.eur"));
    const auto usd = market.values().member_of(
        market_member_kind::curve, curve_member_code("synthetic.test.ir.yield_curve.ois.usd"));
    const auto spot =
        market.values().member_of(market_member_kind::spot, "synthetic.test.spot.eurusd");
    market.values().publish_curve(eur, spot_date, flat(0.03), at);
    market.values().publish_curve(usd, spot_date, flat(0.01), at);
    market.values().publish_spot(spot, 1.0842, at);

    // A surface built after a halt holds no refusal of its own, so its first tick that publishes
    // clears the diagnostic an earlier build of it raised.
    const auto said = std::make_shared<recorded_diagnostics>();
    feed.set_journal(said);

    const auto watch = std::make_shared<recorded_samples>();
    feed.set_watch(watch);

    const std::vector<double> drivers(5, 0.0);
    CHECK(feed.tick({.elapsed_seconds = 1.0, .observed_at = at, .drivers = drivers}) ==
          "15 point(s)");

    // The sample names the vendor as the one view: the clean contributor quotes nothing.
    REQUIRE(watch->samples.size() == 1);
    REQUIRE(watch->samples.front().views.size() == 1);
    CHECK(watch->samples.front().views.front().name == "vendor");
    CHECK(watch->samples.front().views.front().delivered == per_contributor);
    CHECK(said->cleared == std::vector<std::string>{"synthetic.fx_vol.eurusd"});

    for (int i = 0; i < 50 && adapter_ticks.size() < per_contributor; ++i)
        std::this_thread::sleep_for(milliseconds(100));

    // The clean contributor quotes nothing: the store names no feed for a contributor, so a
    // market tick under its name would be dropped. The vendor's points go to its adapter. The
    // adapter's ticks have arrived, so a market tick sent before them would have arrived too.
    CHECK(market_ticks.snapshot().empty());
    const auto quoted = adapter_ticks.snapshot();
    REQUIRE(quoted.size() == per_contributor);
    for (const auto& message : quoted) {
        const auto tick =
            ores::nats::default_wire_codec().decode<ores::marketdata::messaging::adapter_tick>(
                message.data);
        REQUIRE(tick);
        CHECK(tick->id_scheme == "test_ticker");
    }

    // With its one adapter gone the vendor quotes nothing either, and the sample has no view.
    feed.detach("adapter-vendor");
    CHECK(feed.tick({.elapsed_seconds = 1.0, .observed_at = at + seconds(1), .drivers = drivers}) ==
          "0 point(s)");
    REQUIRE(watch->samples.size() == 2);
    CHECK(watch->samples.back().views.empty());
}

namespace {

// The spread of the gaps between the quotes of one surface, as their standard deviation over
// their mean: one for arrivals with no memory, and more than one when the quotes come in bursts.
// The gaps are in the market's operational time, where a law holds whatever the regime does to
// the pace of the clock.
double gap_spread_of_quotes(const ores::analytics::quant::domain::arrival_spec& arrival) {
    using namespace std::chrono;
    using ores::analytics::quant::domain::market_member_kind;
    const std::string name = "synthetic.fx_vol.eurusd";
    manual_run_clock clock(system_clock::now());
    run_market market(clock, {}, 7);
    market.add_block(1, name, 3, 0.2, 0.9);
    market.build(3600.0, 0.0, 1.0);
    ores::nats::service::client nats(ores::testing::make_nats_options());
    nats.connect();
    REQUIRE(nats.is_connected());

    // One vendor views the surface, and its adapter is given every point: a contributor no
    // adapter serves quotes nothing.
    auto input = feed_input();
    input.contributors = {"vendor"};
    fx_vol_surface_feed feed(
        nats, name, "test.synthetic.fx_vol.arrivals", input, 7, market, 1.0, arrival);
    const auto emitter = make_fx_vol_surface_emitter(input, 7);
    REQUIRE(emitter);
    fx_vol_surface_feed::point_targets targets;
    for (std::size_t i = 0; i < emitter->points_per_contributor(); ++i) {
        const auto& point = emitter->points()[i];
        targets.emplace(std::pair{point.expiry_id, point.label},
                        adapter_target{.id = {.id_scheme = "test_ticker",
                                              .external_id = point.expiry_id + point.label,
                                              .field = "BID"},
                                       .subject = "test.synthetic.fx_vol.arrivals.adapter",
                                       .faults = {}});
    }
    feed.attach("adapter-vendor", "vendor", std::move(targets));

    const year_month_day spot_date{year{2026}, November, day{16}};
    const auto flat = [&](double rate) {
        return std::vector<ores::analytics::quant::domain::curve_point>{
            {.date = spot_date, .discount_factor = 1.0},
            {.date = year_month_day{sys_days{spot_date} + days{365}},
             .discount_factor = std::exp(-rate)}};
    };
    const auto at = system_clock::now();
    auto& values = market.values();
    values.publish_curve(
        values.member_of(market_member_kind::curve,
                         curve_member_code("synthetic.test.ir.yield_curve.ois.eur")),
        spot_date,
        flat(0.03),
        at);
    values.publish_curve(
        values.member_of(market_member_kind::curve,
                         curve_member_code("synthetic.test.ir.yield_curve.ois.usd")),
        spot_date,
        flat(0.01),
        at);
    values.publish_spot(
        values.member_of(market_member_kind::spot, "synthetic.test.spot.eurusd"), 1.0842, at);

    feed.start();
    std::vector<double> gaps;
    double last = 0.0;
    std::uint64_t quoted = feed.publish_count();
    for (int i = 0; i < 1500; ++i) {
        const auto fired = market.loop().step();
        REQUIRE(fired);
        // Each tick of the scheduler is a set of quotes of the surface.
        REQUIRE(feed.publish_count() > quoted);
        quoted = feed.publish_count();
        gaps.push_back(fired->tau - last);
        last = fired->tau;
    }
    feed.stop();

    double mean = 0.0;
    for (const double gap : gaps)
        mean += gap;
    mean /= static_cast<double>(gaps.size());
    double variance = 0.0;
    for (const double gap : gaps)
        variance += (gap - mean) * (gap - mean);
    variance /= static_cast<double>(gaps.size());
    return std::sqrt(variance) / mean;
}

}

TEST_CASE("the quotes of a surface arrive as its arrival law states", "[fx_vol_surface_feed]") {
    using ores::analytics::quant::domain::arrival_spec;
    // The gaps of a periodic feed are equal, and those of a Poisson feed spread as far as their
    // mean. A Hawkes feed quotes in bursts, so its gaps spread further.
    const double periodic = gap_spread_of_quotes({.mode = "periodic", .ticks_per_hour = 36.0});
    const double poisson = gap_spread_of_quotes({.mode = "poisson", .ticks_per_hour = 36.0});
    const double hawkes = gap_spread_of_quotes(
        {.mode = "hawkes", .ticks_per_hour = 36.0, .branching_ratio = 0.8, .decay = 0.05});
    CHECK(periodic < 0.05);
    CHECK(poisson > 0.85);
    CHECK(poisson < 1.15);
    INFO("periodic " << periodic << ", poisson " << poisson << ", hawkes " << hawkes);
    CHECK(hawkes > 1.3 * poisson);
}

TEST_CASE("a vendor view of a surface is named in the vendor's namespace",
          "[feeds][fx_vol_surface]") {
    CHECK(ores::synthetic::feed::fx_option_view_name("bloomberg", "AUD", "USD") ==
          "synthetic.bloomberg.fx.fx_option.audusd");
}
