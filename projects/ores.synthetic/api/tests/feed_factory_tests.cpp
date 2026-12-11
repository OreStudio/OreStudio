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
#include "ores.analytics.quant/service/process_factory.hpp"
#include "ores.analytics.quant/service/run_clock.hpp"
#include "ores.analytics.quant/service/tick_scheduler.hpp"
#include "ores.marketdata.api/datum/oresmd_uri_codec.hpp"
#include "ores.marketdata.api/domain/i_feed.hpp"
#include "ores.nats/config/nats_options.hpp"
#include "ores.nats/service/client.hpp"
#include "ores.nats/service/nats_client.hpp"
#include "ores.refdata.api/domain/instrument_code.hpp"
#include "ores.refdata.api/domain/tenor.hpp"
#include "ores.refdata.api/domain/tenor_convention.hpp"
#include "ores.refdata.api/domain/tenor_convention_resolution.hpp"
#include "ores.synthetic.api/domain/fx_spot_generation_config.hpp"
#include "ores.synthetic.api/domain/gmm_component.hpp"
#include "ores.synthetic.api/domain/ir_curve_generation_config.hpp"
#include "ores.synthetic.api/domain/ir_curve_generation_config_process_parameter_value.hpp"
#include "ores.synthetic.api/domain/ir_curve_template_entry.hpp"
#include "ores.synthetic.api/domain/yield_curve_process_parameter_definition.hpp"
#include "ores.synthetic.api/feeds/feed_factory.hpp"
#include "ores.synthetic.api/feeds/fx_spot_feed.hpp"
#include "ores.synthetic.api/feeds/ir_curve_feed.hpp"
#include "ores.testing/nats_options_helper.hpp"
#include <boost/uuid/uuid_generators.hpp>
#include <catch2/catch_approx.hpp>
#include <catch2/catch_test_macros.hpp>
#include <chrono>
#include <cstdint>
#include <memory>
#include <stdexcept>
#include <string>
#include <string_view>
#include <tuple>
#include <vector>

namespace {

using ores::synthetic::domain::fx_spot_generation_config;
using ores::synthetic::domain::gmm_component;
using ores::synthetic::domain::ir_curve_generation_config;
using ores::synthetic::domain::ir_curve_generation_config_process_parameter_value;
using ores::synthetic::domain::ir_curve_template_entry;
using ores::synthetic::domain::yield_curve_process_parameter_definition;
using ores::synthetic::feed::feed_build_context;
using ores::synthetic::feed::feed_build_input;
using ores::synthetic::feed::feed_factory;
using ores::synthetic::feed::fx_spot_feed_build_input;
using ores::synthetic::feed::fx_spot_feed_kind;
using ores::synthetic::feed::ir_curve_feed_build_input;
using ores::synthetic::feed::ir_curve_feed_kind;
using ores::synthetic::feed::make_default_feed_factory;

// An unconnected client pair. Feed construction stores the references only;
// nothing connects or publishes until start().
ores::nats::service::client& nats() {
    static auto instance = ores::nats::service::client(ores::nats::config::nats_options{});
    return instance;
}

ores::nats::service::nats_client& auth_nats() {
    static auto instance = ores::nats::service::nats_client();
    return instance;
}

/// A run with no blocks: its loop and its values, which is all a factory test needs.
ores::analytics::quant::service::run_market& idle_market() {
    static ores::analytics::quant::service::manual_run_clock clock(
        std::chrono::system_clock::time_point{});
    static ores::analytics::quant::service::run_market instance(clock, {}, 42);
    return instance;
}

feed_build_context make_build_context() {
    return feed_build_context{.nats = nats(), .auth_nats = auth_nats(), .market = idle_market()};
}

gmm_component make_component(double mean, double stdev, double weight) {
    gmm_component c;
    c.mean = mean;
    c.stdev = stdev;
    c.weight = weight;
    return c;
}

fx_spot_generation_config make_fx_config() {
    fx_spot_generation_config cfg;
    cfg.base_currency_code = "EUR";
    cfg.quote_currency_code = "USD";
    cfg.oresmd_uri = "oresmd://fx/EUR?type=quote&instrument=fx_spot&quote=rate&ccy=USD";
    cfg.source_name = "eur_usd_test";
    cfg.process_type = "geometric";
    // "fixed" so the factory takes gmm_initial_price as-is -- the fixing
    // path needs a live authenticated market-data round trip.
    cfg.price_source = "fixed";
    cfg.gmm_initial_price = 1.1;
    cfg.ticks_per_hour = 60;
    return cfg;
}

// SPOT/1M catalog with a single DEPOSIT instrument, mirroring the fixture in
// ir_curve_template_resolver_tests.cpp -- enough for resolve() to derive the
// entry a tick loop needs.
ores::synthetic::feed::ir_curve_refdata_context make_refdata_context() {
    using ores::refdata::domain::instrument_code;
    using ores::refdata::domain::tenor;
    using ores::refdata::domain::tenor_convention_resolution;

    ores::synthetic::feed::ir_curve_refdata_context ctx;

    tenor spot;
    spot.code = "SPOT";
    spot.kind = "PERIOD";
    spot.unit = "DAY";
    spot.multiplier = 0;
    ctx.tenors_by_code.emplace("SPOT", spot);

    // A short ladder: a month, a quarter and two years, so a curve can name more
    // than one rung and the months and years units are both exercised.
    for (const auto& [code, unit, multiplier] : {std::tuple{"1M", "MONTH", 1},
                                                 std::tuple{"3M", "MONTH", 3},
                                                 std::tuple{"2Y", "YEAR", 2}}) {
        tenor t;
        t.code = code;
        t.kind = "PERIOD";
        t.unit = unit;
        t.multiplier = multiplier;
        ctx.tenors_by_code.emplace(code, t);
    }

    ctx.convention.code = "RATES_SPOT_FORWARD";
    ctx.convention.measured_from = "SPOT";
    ctx.convention.resolution_algorithm = "ANCHOR_OFFSET";

    for (const auto& code : {"SPOT", "1M", "3M", "2Y"}) {
        tenor_convention_resolution r;
        r.convention_code = "RATES_SPOT_FORWARD";
        r.tenor_code = code;
        ctx.resolutions_by_tenor.emplace(code, r);
    }

    instrument_code depo;
    depo.code = "DEPO";
    depo.curve_role = "DEPOSIT";
    ctx.instrument_codes_by_code.emplace("DEPO", depo);

    ctx.horizon = std::chrono::year{2026} / std::chrono::January / 1;
    ctx.spot = ctx.horizon;
    return ctx;
}

// A VASICEK config with the full {definition, value} pair set the mapping layer
// requires (kappa/theta/sigma/initial_rate), price_source "fixed".
struct ir_fixture {
    ir_curve_generation_config config;
    std::vector<ir_curve_template_entry> entries;
    std::vector<ir_curve_generation_config_process_parameter_value> values;
    std::vector<yield_curve_process_parameter_definition> definitions;
    ores::synthetic::feed::ir_curve_refdata_context refctx;
};

ir_fixture make_ir_fixture() {
    ir_fixture f;
    f.config.currency_code = "USD";
    f.config.index_family = "SOFR";
    f.config.role = "discount";
    f.config.source_name = "usd_sofr_test";
    f.config.process_type = "VASICEK";
    f.config.ticks_per_hour = 60;

    ir_curve_template_entry e;
    e.sequence_index = 0;
    e.start_tenor_code = "SPOT";
    e.end_tenor_code = "1M";
    e.instrument_code = "DEPO";
    f.entries.push_back(e);

    for (const std::string_view name : {"kappa", "theta", "sigma", "initial_rate"}) {
        yield_curve_process_parameter_definition d;
        d.process_type_code = "VASICEK";
        d.parameter_name = name;
        d.id = boost::uuids::random_generator()();
        f.definitions.push_back(d);

        ir_curve_generation_config_process_parameter_value v;
        v.parameter_definition_id = d.id;
        v.parameter_value = name == "sigma" ? 0.01 : (name == "initial_rate" ? 0.04 : 0.05);
        f.values.push_back(v);
    }

    f.refctx = make_refdata_context();
    return f;
}

// A minimal i_feed stub proving make() dispatches to whatever builder is
// registered for the kind -- the registration point for future asset classes.
class stub_feed final : public ores::marketdata::domain::i_feed {
public:
    const std::string& source_name() const override {
        return source_name_;
    }
    const std::vector<std::string>& series_uris() const override {
        return series_uris_;
    }
    const std::string& role() const override {
        return role_;
    }
    const std::string& nats_subject() const override {
        return nats_subject_;
    }
    std::string_view kind() const override {
        return "stub";
    }
    void start() override {}
    void stop() override {}
    std::uint64_t publish_count() const override {
        return 0;
    }

private:
    std::string source_name_{"stub"};
    std::vector<std::string> series_uris_{"STUB/KEY"};
    std::string role_;
    std::string nats_subject_{"synthetic.v1.ops.tick.stub"};
};

}

TEST_CASE("make_default_feed_factory registers every kind", "[feed_factory]") {
    const auto factory = make_default_feed_factory();
    CHECK(factory.kinds() ==
          std::vector<std::string>{
              std::string(ores::synthetic::feed::cap_floor_vol_surface_feed_kind),
              std::string(fx_spot_feed_kind),
              std::string(ores::synthetic::feed::fx_vol_surface_feed_kind),
              std::string(ir_curve_feed_kind),
              std::string(ores::synthetic::feed::swaption_vol_surface_feed_kind)});
}

TEST_CASE("factory::make constructs an fx_spot_feed from its persisted config", "[feed_factory]") {
    const auto factory = make_default_feed_factory();
    auto input = fx_spot_feed_build_input{make_fx_config(), {make_component(0.0, 0.1, 1.0)}};

    const auto feed = factory.make(std::string(fx_spot_feed_kind), make_build_context(), input);

    const auto* fx = dynamic_cast<const ores::synthetic::feed::fx_spot_feed*>(feed.get());
    REQUIRE(fx != nullptr);
    CHECK(fx->source_name() == "eur_usd_test");
    CHECK(fx->quote_uri() == "oresmd://fx/EUR?type=quote&instrument=fx_spot&quote=rate&ccy=USD");
    CHECK(fx->series_uris() ==
          std::vector<std::string>{
              "oresmd://fx/EUR?type=series&instrument=fx_spot&quote=rate&ccy=USD"});
    CHECK(fx->role().empty());
    CHECK(fx->publish_count() == 0);
}

TEST_CASE("factory::make refuses an fx_spot config whose URI is not the quote of its pair",
          "[feed_factory]") {
    const auto factory = make_default_feed_factory();

    auto other_pair = make_fx_config();
    other_pair.oresmd_uri = "oresmd://fx/GBP?type=quote&instrument=fx_spot&quote=rate&ccy=USD";
    CHECK_THROWS_AS(
        factory.make(std::string(fx_spot_feed_kind),
                     make_build_context(),
                     fx_spot_feed_build_input{other_pair, {make_component(0.0, 0.1, 1.0)}}),
        std::invalid_argument);

    auto a_series = make_fx_config();
    a_series.oresmd_uri = "oresmd://fx/EUR?type=series&instrument=fx_spot&quote=rate&ccy=USD";
    CHECK_THROWS_AS(
        factory.make(std::string(fx_spot_feed_kind),
                     make_build_context(),
                     fx_spot_feed_build_input{a_series, {make_component(0.0, 0.1, 1.0)}}),
        std::invalid_argument);

    auto an_ore_key = make_fx_config();
    an_ore_key.oresmd_uri = "FX/RATE/EUR/USD";
    CHECK_THROWS_AS(
        factory.make(std::string(fx_spot_feed_kind),
                     make_build_context(),
                     fx_spot_feed_build_input{an_ore_key, {make_component(0.0, 0.1, 1.0)}}),
        std::invalid_argument);
}

TEST_CASE("factory::make constructs an ir_curve_feed from its persisted config", "[feed_factory]") {
    const auto factory = make_default_feed_factory();
    const auto f = make_ir_fixture();
    const auto input =
        ir_curve_feed_build_input{f.config, f.entries, f.values, f.definitions, f.refctx};

    const auto feed = factory.make(std::string(ir_curve_feed_kind), make_build_context(), input);

    const auto* ir = dynamic_cast<const ores::synthetic::feed::ir_curve_feed*>(feed.get());
    REQUIRE(ir != nullptr);
    CHECK(ir->source_name() == "usd_sofr_test");
    CHECK(ir->role() == "discount");
    // A curve is a series: the pillar starts at spot and the overnight index has the tenor 1D.
    CHECK(ir->series_uris() ==
          std::vector<std::string>{
              "oresmd://ir/USD?type=series&instrument=ir_swap&quote=rate&fwd_start=0D&tenor=1D"});
    CHECK(ir->publish_count() == 0);
}

TEST_CASE("a_curve_publishes_one_datum_per_pillar_of_the_one_series_its_series_uris_name",
          "[feed_factory]") {
    const auto factory = make_default_feed_factory();
    const auto f = make_ir_fixture();
    const auto feed = factory.make(
        std::string(ir_curve_feed_kind),
        make_build_context(),
        ir_curve_feed_build_input{f.config, f.entries, f.values, f.definitions, f.refctx});
    const auto* ir = dynamic_cast<const ores::synthetic::feed::ir_curve_feed*>(feed.get());
    REQUIRE(ir != nullptr);

    // The quote is a datum of the market data model: a spot-starting swap rate on
    // the overnight index, maturing at the pillar's own tenor.
    REQUIRE(ir->datum_uris().size() == f.entries.size());
    CHECK(ir->datum_uris().front() ==
          "oresmd://ir/USD?type=quote&instrument=ir_swap&quote=rate&fwd_start=0D&tenor=1D"
          "&term=1M");

    // The ingest derives the series from that datum and no other thing, so the
    // series the feed says it publishes into is the series of the datum it
    // publishes: a bootstrap reads the second by naming the first.
    namespace datum = ores::marketdata::datum;
    std::vector<std::string> derived;
    for (const auto& uri : ir->datum_uris()) {
        const auto read = datum::oresmd_uri_codec::read(uri);
        REQUIRE(read.has_value());
        const auto series = datum::oresmd_uri_codec::write(datum::series_of(*read));
        REQUIRE(series.has_value());
        if (derived.empty() || derived.back() != *series)
            derived.push_back(*series);
    }
    CHECK(derived == ir->series_uris());
    CHECK(ir->series_uris() ==
          std::vector<std::string>{
              "oresmd://ir/USD?type=series&instrument=ir_swap&quote=rate&fwd_start=0D&tenor=1D"});
}

TEST_CASE("every_rung_of_a_curve_is_its_own_term_of_the_one_series_it_shares", "[feed_factory]") {
    const auto factory = make_default_feed_factory();
    auto f = make_ir_fixture();
    // A spot-starting ladder, as the seeded demo curve is: three tenors, one series,
    // three terms. A pillar of the bootstrap names the series and finds its rung by
    // its end tenor.
    auto second = f.entries.front();
    second.sequence_index = 1;
    second.end_tenor_code = "3M";
    auto third = f.entries.front();
    third.sequence_index = 2;
    third.end_tenor_code = "2Y";
    f.entries.push_back(second);
    f.entries.push_back(third);

    const auto feed = factory.make(
        std::string(ir_curve_feed_kind),
        make_build_context(),
        ir_curve_feed_build_input{f.config, f.entries, f.values, f.definitions, f.refctx});
    const auto* ir = dynamic_cast<const ores::synthetic::feed::ir_curve_feed*>(feed.get());
    REQUIRE(ir != nullptr);

    CHECK(ir->series_uris().size() == 1);
    REQUIRE(ir->datum_uris().size() == 3);
    CHECK(ir->datum_uris()[1] ==
          "oresmd://ir/USD?type=quote&instrument=ir_swap&quote=rate&fwd_start=0D&tenor=1D"
          "&term=3M");
    CHECK(ir->datum_uris()[2] ==
          "oresmd://ir/USD?type=quote&instrument=ir_swap&quote=rate&fwd_start=0D&tenor=1D"
          "&term=2Y");
}

TEST_CASE("an ir_curve_feed's series carries the tenor of its index, so two index tenors are "
          "two series that can run together",
          "[feed_factory]") {
    const auto factory = make_default_feed_factory();

    auto six_month = make_ir_fixture();
    six_month.config.currency_code = "EUR";
    six_month.config.index_family = "euribor";
    six_month.config.tenor = "6M";
    auto three_month = six_month;
    three_month.config.tenor = "3M";

    const auto make = [&](const ir_fixture& f) {
        return factory.make(
            std::string(ir_curve_feed_kind),
            make_build_context(),
            ir_curve_feed_build_input{f.config, f.entries, f.values, f.definitions, f.refctx});
    };
    const auto six = make(six_month);
    const auto three = make(three_month);

    CHECK(six->series_uris() ==
          std::vector<std::string>{
              "oresmd://ir/EUR?type=series&instrument=ir_swap&quote=rate&fwd_start=0D&tenor=6M"});
    CHECK(three->series_uris() ==
          std::vector<std::string>{
              "oresmd://ir/EUR?type=series&instrument=ir_swap&quote=rate&fwd_start=0D&tenor=3M"});
    CHECK(six->series_uris() != three->series_uris());
}

TEST_CASE("an overnight ir_curve_feed, FOMC variant included, has the index tenor 1D",
          "[feed_factory]") {
    const auto factory = make_default_feed_factory();
    auto f = make_ir_fixture();
    f.config.tenor = "FOMC";

    const auto feed = factory.make(
        std::string(ir_curve_feed_kind),
        make_build_context(),
        ir_curve_feed_build_input{f.config, f.entries, f.values, f.definitions, f.refctx});

    CHECK(feed->series_uris() ==
          std::vector<std::string>{
              "oresmd://ir/USD?type=series&instrument=ir_swap&quote=rate&fwd_start=0D&tenor=1D"});
}

TEST_CASE("factory::make derives the producer subject from the source name, for every kind",
          "[feed_factory]") {
    const auto factory = make_default_feed_factory();
    const auto f = make_ir_fixture();

    auto fx = fx_spot_feed_build_input{make_fx_config(), {make_component(0.0, 0.1, 1.0)}};
    CHECK(factory.make(std::string(fx_spot_feed_kind), make_build_context(), fx)->nats_subject() ==
          "synthetic.v1.ops.tick.eur_usd_test");

    auto ir = ir_curve_feed_build_input{f.config, f.entries, f.values, f.definitions, f.refctx};
    CHECK(factory.make(std::string(ir_curve_feed_kind), make_build_context(), ir)->nats_subject() ==
          "synthetic.v1.ops.tick.usd_sofr_test");
}

TEST_CASE("factory::make rejects an unknown kind", "[feed_factory]") {
    const auto factory = make_default_feed_factory();
    const auto input = fx_spot_feed_build_input{make_fx_config(), {make_component(0.0, 0.1, 1.0)}};
    CHECK_THROWS_AS(factory.make("equities", make_build_context(), input), std::invalid_argument);
}

TEST_CASE("factory::make rejects a build input that is not the kind's own", "[feed_factory]") {
    const auto factory = make_default_feed_factory();
    const auto f = make_ir_fixture();
    const auto input =
        ir_curve_feed_build_input{f.config, f.entries, f.values, f.definitions, f.refctx};
    CHECK_THROWS_AS(factory.make(std::string(fx_spot_feed_kind), make_build_context(), input),
                    std::invalid_argument);
}

TEST_CASE("factory::make dispatches to a replacement registration for a kind", "[feed_factory]") {
    feed_factory factory;
    factory.register_kind(
        std::string(fx_spot_feed_kind), [](const feed_build_context&, const feed_build_input&) {
            return std::shared_ptr<ores::marketdata::domain::i_feed>(new stub_feed());
        });

    const auto input = fx_spot_feed_build_input{make_fx_config(), {make_component(0.0, 0.1, 1.0)}};
    const auto feed = factory.make(std::string(fx_spot_feed_kind), make_build_context(), input);

    CHECK(dynamic_cast<const stub_feed*>(feed.get()) != nullptr);
    CHECK(feed->source_name() == "stub");
}

TEST_CASE("a config row's arrival mode reaches the feed it builds", "[feed_factory]") {
    const auto factory = make_default_feed_factory();

    auto hawkes_config = make_fx_config();
    hawkes_config.arrival_mode = "hawkes";
    hawkes_config.branching_ratio = 0.5;
    hawkes_config.decay = 10.0;
    const auto hawkes = fx_spot_feed_build_input{hawkes_config, {make_component(0.0, 0.1, 1.0)}};
    CHECK(factory.make(std::string(fx_spot_feed_kind), make_build_context(), hawkes));

    auto refused_config = make_fx_config();
    refused_config.arrival_mode = "hawkes";
    refused_config.branching_ratio = 1.0;
    refused_config.decay = 10.0;
    const auto refused = fx_spot_feed_build_input{refused_config, {make_component(0.0, 0.1, 1.0)}};
    CHECK_THROWS_AS(factory.make(std::string(fx_spot_feed_kind), make_build_context(), refused),
                    std::invalid_argument);
}

TEST_CASE("a process that cannot step by elapsed time is refused a non-periodic arrival",
          "[feed_factory]") {
    const auto factory = make_default_feed_factory();
    auto f = make_ir_fixture();
    f.config.arrival_mode = "poisson";

    const auto refused =
        ir_curve_feed_build_input{f.config, f.entries, f.values, f.definitions, f.refctx};
    CHECK_THROWS_AS(factory.make(std::string(ir_curve_feed_kind), make_build_context(), refused),
                    std::invalid_argument);

    // The same curve on a periodic arrival builds, so the refusal names the
    // pairing rather than the config.
    f.config.arrival_mode = "periodic";
    const auto accepted =
        ir_curve_feed_build_input{f.config, f.entries, f.values, f.definitions, f.refctx};
    CHECK(factory.make(std::string(ir_curve_feed_kind), make_build_context(), accepted));
}

TEST_CASE("two feeds register with one scheduler and leave it on stop", "[feed_factory]") {
    // The run has one clock: starting a feed registers its tick body, and
    // stopping it takes the body out again.
    ores::analytics::quant::service::manual_run_clock clock(
        std::chrono::system_clock::time_point{});
    ores::analytics::quant::service::run_market market(clock, {}, 42);
    const auto context =
        feed_build_context{.nats = nats(), .auth_nats = auth_nats(), .market = market};

    const auto factory = make_default_feed_factory();
    auto fx = fx_spot_feed_build_input{make_fx_config(), {make_component(0.0, 0.1, 1.0)}};

    auto other = make_fx_config();
    other.base_currency_code = "GBP";
    other.quote_currency_code = "USD";
    other.oresmd_uri = "oresmd://fx/GBP?type=quote&instrument=fx_spot&quote=rate&ccy=USD";
    other.source_name = "gbp_usd_test";
    auto gbp = fx_spot_feed_build_input{other, {make_component(0.0, 0.1, 1.0)}};

    const auto first = factory.make(std::string(fx_spot_feed_kind), context, fx);
    const auto second = factory.make(std::string(fx_spot_feed_kind), context, gbp);
    REQUIRE(first);
    REQUIRE(second);

    first->start();
    second->start();
    CHECK(market.loop().size() == 2);

    // The scheduler owns the order, so a step is one tick of one series.
    CHECK(market.loop().step().has_value());

    first->stop();
    second->stop();
    CHECK(market.loop().size() == 0);
}

TEST_CASE("one clock drives every feed and each counts what it ticks", "[feed_factory]") {
    // The defect this pins: a feed's publish count used to come from a clock it
    // no longer runs, so it read zero however many ticks the scheduler made.
    ores::analytics::quant::service::manual_run_clock clock(
        std::chrono::system_clock::time_point{});
    ores::analytics::quant::service::run_market market(clock, {}, 42);
    const auto context =
        feed_build_context{.nats = nats(), .auth_nats = auth_nats(), .market = market};

    const auto factory = make_default_feed_factory();
    auto eur = fx_spot_feed_build_input{make_fx_config(), {make_component(0.0, 0.1, 1.0)}};

    auto other = make_fx_config();
    other.base_currency_code = "GBP";
    other.quote_currency_code = "USD";
    other.oresmd_uri = "oresmd://fx/GBP?type=quote&instrument=fx_spot&quote=rate&ccy=USD";
    other.source_name = "gbp_usd_test";
    auto gbp = fx_spot_feed_build_input{other, {make_component(0.0, 0.1, 1.0)}};

    const auto first = factory.make(std::string(fx_spot_feed_kind), context, eur);
    const auto second = factory.make(std::string(fx_spot_feed_kind), context, gbp);
    first->start();
    second->start();

    constexpr int ticks = 20;
    for (int i = 0; i < ticks; ++i)
        REQUIRE(market.loop().step().has_value());

    // One series ticks per step, so the two counts add up to the steps taken.
    CHECK(first->publish_count() + second->publish_count() == ticks);
    CHECK(first->publish_count() > 0);
    CHECK(second->publish_count() > 0);

    first->stop();
    second->stop();
}

TEST_CASE("one run seed draws the same prices for a series, and another seed or series does not",
          "[feed_factory]") {
    const auto prices = [](std::uint64_t run_seed, std::string_view source) {
        auto process = ores::analytics::quant::service::process_factory::make_process(
            "geometric",
            {0.0},
            {0.01},
            {1.0},
            1.1,
            ores::synthetic::feed::price_stream_for(run_seed, source));
        std::vector<double> values;
        for (int i = 0; i < 5; ++i)
            values.push_back(process->next());
        return values;
    };

    CHECK(prices(42, "synthetic.demo.eurusd") == prices(42, "synthetic.demo.eurusd"));
    CHECK(prices(42, "synthetic.demo.eurusd") != prices(43, "synthetic.demo.eurusd"));
    CHECK(prices(42, "synthetic.demo.eurusd") != prices(42, "synthetic.demo.gbpusd"));
}

TEST_CASE("the default market speed keeps a curve at one tick a minute stepping a day",
          "[feed_factory]") {
    using ores::synthetic::feed::curve_step_years;
    CHECK(curve_step_years(1440.0, 60.0) == Catch::Approx(1.0 / 365.0).epsilon(1e-12));
    // The rate decides how often a curve looks: four times the rate is a quarter of the step.
    CHECK(curve_step_years(1440.0, 240.0) == Catch::Approx(1.0 / 365.0 / 4.0).epsilon(1e-12));
    // The speed decides how fast its calendar runs: a tenth of the speed is a tenth of the step.
    CHECK(curve_step_years(144.0, 60.0) == Catch::Approx(1.0 / 3650.0).epsilon(1e-12));
}

TEST_CASE("a_curve_started_from_a_fixing_records_it_and_takes_its_rate", "[feed_factory]") {
    auto ctx = make_build_context();
    const auto f = make_ir_fixture();
    ores::synthetic::feed::ir_curve_start start;
    start.source.from_fixing = true;
    start.source.item = "oresmd://ir/SEK?type=fixing&index=ibor&name=SWESTR";
    start.source.provider_code = "riksbank";
    start.source.value = *ores::utility::decimal::decimal::from_string("-0.0005");
    start.rate = -0.0005;

    const auto feed = ores::synthetic::feed::make_ir_curve_feed(
        ctx.nats, f.config, f.entries, f.values, f.definitions, f.refctx, ctx.market, {}, start);

    const auto recorded = feed->start_source();
    REQUIRE(recorded.has_value());
    CHECK(recorded->from_fixing);
    CHECK(recorded->provider_code == "riksbank");
    CHECK(recorded->value.to_string() == "-0.0005");
}

TEST_CASE("a_curve_with_no_fixing_records_the_fixed_rate_it_kept_and_why", "[feed_factory]") {
    auto ctx = make_build_context();
    const auto f = make_ir_fixture();
    ores::synthetic::feed::ir_curve_start start;
    start.source.note = "No series of the class policy publishes an overnight rate in CHF";

    const auto feed = ores::synthetic::feed::make_ir_curve_feed(
        ctx.nats, f.config, f.entries, f.values, f.definitions, f.refctx, ctx.market, {}, start);

    const auto recorded = feed->start_source();
    REQUIRE(recorded.has_value());
    CHECK_FALSE(recorded->from_fixing);
    CHECK(recorded->value.to_string() == "0.04");
    CHECK(recorded->note.find("CHF") != std::string::npos);
}

TEST_CASE("a_curve_the_policy_refuses_to_start_without_a_fixing_does_not_start", "[feed_factory]") {
    auto ctx = make_build_context();
    const auto f = make_ir_fixture();
    ores::synthetic::feed::ir_curve_start start;
    start.refused = true;
    start.source.note = "No overnight rate has a fixing";

    CHECK_THROWS_AS(ores::synthetic::feed::make_ir_curve_feed(ctx.nats,
                                                              f.config,
                                                              f.entries,
                                                              f.values,
                                                              f.definitions,
                                                              f.refctx,
                                                              ctx.market,
                                                              {},
                                                              start),
                    std::runtime_error);
}

TEST_CASE("a_curve_whose_series_cannot_be_read_keeps_its_fixed_rate_and_says_why",
          "[feed_factory]") {
    auto ctx = make_build_context();
    const auto f = make_ir_fixture();
    const ores::synthetic::feed::calibration_policy policy;

    const auto start =
        ores::synthetic::feed::resolve_ir_start(ctx.auth_nats, f.config, policy, nullptr);

    CHECK_FALSE(start.refused);
    CHECK_FALSE(start.rate.has_value());
    CHECK_FALSE(start.source.from_fixing);
    CHECK(start.source.note.find("could not be read") != std::string::npos);
}

TEST_CASE("a_curve_the_policy_refuses_when_its_series_cannot_be_read_is_refused",
          "[feed_factory]") {
    auto ctx = make_build_context();
    const auto f = make_ir_fixture();
    ores::synthetic::feed::calibration_policy policy;
    policy.fallback_code = "refuse";

    const auto start =
        ores::synthetic::feed::resolve_ir_start(ctx.auth_nats, f.config, policy, nullptr);

    CHECK(start.refused);
    CHECK(start.source.note.find("refuses to start without a fixing") != std::string::npos);
}

TEST_CASE("a projection curve writes its curve on the run's board under its own name",
          "[feed_factory]") {
    // A cap surface prices its caplets on its index's projection curve, and an FX surface strikes
    // against its currency's discounting curve, so each curve is read by its own name and a
    // projection curve never replaces the discounts.
    ores::nats::service::client nats(ores::testing::make_nats_options());
    nats.connect();
    REQUIRE(nats.is_connected());
    ores::analytics::quant::service::manual_run_clock clock(std::chrono::system_clock::now());
    ores::analytics::quant::service::run_market market(clock, {}, 42);
    const auto usd =
        market.values().member_of(ores::analytics::quant::domain::market_member_kind::curve,
                                  ores::synthetic::feed::curve_member_code("usd_sofr_test"));
    const ores::analytics::quant::service::tick_context tick{
        .elapsed_seconds = 1.0, .observed_at = std::chrono::system_clock::now()};

    auto projection = make_ir_fixture();
    projection.config.role = "projection";
    projection.config.tenor = "3M";
    projection.config.source_name = "usd_libor_3m_test";
    const auto projecting = ores::synthetic::feed::make_ir_curve_feed(nats,
                                                                      projection.config,
                                                                      projection.entries,
                                                                      projection.values,
                                                                      projection.definitions,
                                                                      projection.refctx,
                                                                      market);
    projecting->tick(tick);
    CHECK_FALSE(market.values().view(usd).published);
    const auto libor =
        market.values().find(ores::analytics::quant::domain::market_member_kind::curve,
                             ores::synthetic::feed::curve_member_code("usd_libor_3m_test"));
    REQUIRE(libor);
    CHECK(market.values().view(*libor).published);

    const auto f = make_ir_fixture();
    const auto discounting = ores::synthetic::feed::make_ir_curve_feed(
        nats, f.config, f.entries, f.values, f.definitions, f.refctx, market);
    discounting->tick(tick);
    CHECK(market.values().view(usd).published);
}

TEST_CASE("a discounting curve writes the board under its own name only", "[feed_factory]") {
    // A surface names the curves it strikes against, so a demo curve that stops at two years
    // must not replace the vendor curve of the same currency that a surface names.
    ores::nats::service::client nats(ores::testing::make_nats_options());
    nats.connect();
    REQUIRE(nats.is_connected());
    ores::analytics::quant::service::manual_run_clock clock(std::chrono::system_clock::now());
    ores::analytics::quant::service::run_market market(clock, {}, 42);
    using ores::analytics::quant::domain::market_member_kind;
    using ores::synthetic::feed::curve_member_code;
    const auto vendor_usd =
        market.values().member_of(market_member_kind::curve,
                                  curve_member_code("synthetic.bloomberg.ir.yield_curve.sofr.usd"));
    const auto demo_usd = market.values().member_of(
        market_member_kind::curve, curve_member_code("synthetic.demo.ir.yield_curve.sofr.usd"));

    auto f = make_ir_fixture();
    f.config.source_name = "synthetic.demo.ir.yield_curve.sofr.usd";
    const auto demo_curve = ores::synthetic::feed::make_ir_curve_feed(
        nats, f.config, f.entries, f.values, f.definitions, f.refctx, market);
    demo_curve->tick({.elapsed_seconds = 1.0, .observed_at = std::chrono::system_clock::now()});

    CHECK(market.values().view(demo_usd).published);
    CHECK_FALSE(market.values().view(vendor_usd).published);
}

TEST_CASE("a curve publishes the volatility state of its process under its own name",
          "[feed_factory]") {
    // A surface struck against the curve follows its process's volatility, so the board holds
    // it under the name the surface's contract gives its underlying.
    ores::nats::service::client nats(ores::testing::make_nats_options());
    nats.connect();
    REQUIRE(nats.is_connected());
    ores::analytics::quant::service::manual_run_clock clock(std::chrono::system_clock::now());
    ores::analytics::quant::service::run_market market(clock, {}, 42);
    using ores::analytics::quant::domain::market_member_kind;

    const auto f = make_ir_fixture();
    const auto curve = ores::synthetic::feed::make_ir_curve_feed(
        nats, f.config, f.entries, f.values, f.definitions, f.refctx, market);
    const auto member =
        market.values().find(market_member_kind::volatility_state, f.config.source_name);
    REQUIRE(member.has_value());
    CHECK_FALSE(market.values().view(*member).published);

    curve->tick({.elapsed_seconds = 1.0, .observed_at = std::chrono::system_clock::now()});

    const auto view = market.values().view(*member);
    REQUIRE(view.published);
    // The fixture's Vasicek sigma is 0.01, a constant variance.
    REQUIRE(view.volatility.factor_count == 1);
    CHECK(view.volatility.variance() == Catch::Approx(1e-4));
    CHECK(view.volatility.long_run_variance() == Catch::Approx(1e-4));
    CHECK(view.volatility.factors[0].reversion == 0.0);
}
