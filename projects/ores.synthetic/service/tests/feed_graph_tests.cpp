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
#include "../src/feed_graph.hpp"
#include "../src/feed_node_journal.hpp"
#include "../src/source_control.hpp"
#include "ores.synthetic.api/feeds/cap_floor_vol_surface_feed.hpp"
#include "ores.synthetic.api/feeds/fx_spot_feed.hpp"
#include "ores.synthetic.api/feeds/fx_vol_surface_feed.hpp"
#include "ores.synthetic.api/feeds/ir_curve_feed.hpp"
#include <catch2/catch_test_macros.hpp>
#include <set>
#include <string>
#include <vector>

namespace {

using ores::synthetic::messaging::feed_graph_node;
using ores::synthetic::service::build_feed_graph;
using ores::synthetic::service::derive_states;
using ores::synthetic::service::feed_graph;
using ores::synthetic::service::feed_kind;
using ores::synthetic::service::feed_start_target;
using ores::synthetic::service::graph_source;

const feed_kind spot_kind{.kind = std::string(ores::synthetic::feed::fx_spot_feed_kind)};
const feed_kind curve_kind{.kind = std::string(ores::synthetic::feed::ir_curve_feed_kind)};
const feed_kind surface_kind{.kind = std::string(ores::synthetic::feed::fx_vol_surface_feed_kind),
                             .held_by_adapters = true};

const std::string spot = "synthetic.bloomberg.fx.fx_spot.audusd";
const std::string aud = "synthetic.bloomberg.ir.yield_curve.aonia.aud";
const std::string usd = "synthetic.bloomberg.ir.yield_curve.sofr.usd";
const std::string latent = "synthetic.latent.fx.fx_vol_surface.audusd";
const std::string bbg_view = "synthetic.bloomberg.fx.fx_option.audusd";
const std::string ice_view = "synthetic.ice.fx.fx_option.audusd";

feed_start_target upstream(const feed_kind& kind, const std::string& name) {
    feed_start_target t;
    t.row.kind = &kind;
    t.row.candidate.source_name = name;
    t.container_provider_code = "bloomberg";
    t.container_is_system = true;
    return t;
}

feed_start_target surface() {
    feed_start_target t;
    t.row.kind = &surface_kind;
    t.row.candidate.source_name = latent;
    t.row.candidate.fx_pair = std::pair{std::string("AUD"), std::string("USD")};
    t.row.candidate.inputs = {.spot = spot, .base_curve = aud, .quote_curve = usd};
    t.row.candidate.views = {
        {"c-bbg", {.provider_code = "bloomberg", .view_id = "v-bbg", .source_name = bbg_view}},
        {"c-ice", {.provider_code = "ice", .view_id = "v-ice", .source_name = ice_view}}};
    t.container_provider_code = "latent";
    t.container_is_system = true;
    return t;
}

feed_graph audusd() {
    return build_feed_graph({upstream(spot_kind, spot),
                             upstream(curve_kind, aud),
                             upstream(curve_kind, usd),
                             surface()},
                            {{.name = "bloomberg-a", .provider_code = "bloomberg"},
                             {.name = "ice-a", .provider_code = "ice"}});
}

const feed_graph_node& node(const feed_graph& g, const std::string& name) {
    const auto found = std::ranges::find(g.nodes, name, &feed_graph_node::name);
    REQUIRE(found != g.nodes.end());
    return *found;
}

}

TEST_CASE("the graph names every node and the input each reads", "[feed_graph]") {
    const auto g = audusd();
    CHECK(node(g, spot).kind == "upstream");
    CHECK(node(g, latent).kind == "latent");
    CHECK(node(g, ice_view).kind == "view");
    CHECK(node(g, "ice-a").kind == "source");
    const auto has = [&g](const std::string& from, const std::string& to, const std::string& role) {
        return std::ranges::any_of(g.edges, [&](const auto& e) {
            return e.node == from && e.input == to && e.role == role;
        });
    };
    CHECK(has(latent, spot, "spot"));
    CHECK(has(latent, aud, "base_curve"));
    CHECK(has(latent, usd, "quote_curve"));
    CHECK(has(ice_view, latent, "surface"));
    CHECK(has(ice_view, "ice-a", "source"));
    CHECK(has(spot, "bloomberg-a", "source"));
}

TEST_CASE("a swaption surface is latent and its views read it below its curve", "[feed_graph]") {
    const feed_kind swaption_kind{
        .kind = std::string(ores::synthetic::feed::swaption_vol_surface_feed_kind),
        .held_by_adapters = true};
    const std::string swaptions = "synthetic.latent.ir.swaption_vol_surface.usd";
    feed_start_target t;
    t.row.kind = &swaption_kind;
    t.row.candidate.source_name = swaptions;
    t.row.candidate.inputs.base_curve = usd;
    t.row.candidate.swaption_points = {{"USD", "1Y", "10Y", "ATM"}};
    const std::string view = "synthetic.ice.ir.swaption.usd";
    t.row.candidate.views = {
        {"c-ice", {.provider_code = "ice", .view_id = "v-ice", .source_name = view}}};
    t.container_provider_code = "latent";
    t.container_is_system = true;

    auto g = build_feed_graph({upstream(curve_kind, usd), t},
                              {{.name = "ice-a", .provider_code = "ice"}});
    CHECK(node(g, swaptions).kind == "latent");
    CHECK(node(g, view).kind == "view");
    CHECK(std::ranges::any_of(g.edges, [&](const auto& e) {
        return e.node == swaptions && e.input == usd && e.role == "base_curve";
    }));

    // The surface follows its curve, so a stopped curve starves the surface and its view.
    derive_states(g, {usd});
    CHECK(node(g, swaptions).state == "starved");
    CHECK(node(g, view).state == "starved");
}

TEST_CASE("a cap surface reads the swaption surface whose state it shares, so a stopped swaption "
          "surface starves its caps",
          "[feed_graph]") {
    const feed_kind swaption_kind{
        .kind = std::string(ores::synthetic::feed::swaption_vol_surface_feed_kind),
        .held_by_adapters = true};
    const feed_kind cap_kind{
        .kind = std::string(ores::synthetic::feed::cap_floor_vol_surface_feed_kind),
        .held_by_adapters = true};
    const std::string libor = "synthetic.ice.ir.yield_curve.libor.usd.6m";
    const std::string swaptions = "synthetic.latent.ir.swaption_vol_surface.usd";
    const std::string caps = "synthetic.latent.ir.cap_floor_vol_surface.usd.libor.6m";
    const std::string view = "synthetic.ice.ir.cap_floor.usd.libor.6m";

    feed_start_target s;
    s.row.kind = &swaption_kind;
    s.row.candidate.source_name = swaptions;
    s.row.candidate.inputs.base_curve = usd;
    s.container_provider_code = "latent";
    s.container_is_system = true;
    feed_start_target c;
    c.row.kind = &cap_kind;
    c.row.candidate.source_name = caps;
    c.row.candidate.inputs = {.base_curve = usd, .quote_curve = libor, .shared_surface = swaptions};
    c.row.candidate.views = {
        {"c-ice", {.provider_code = "ice", .view_id = "v-ice", .source_name = view}}};
    c.container_provider_code = "latent";
    c.container_is_system = true;

    auto g = build_feed_graph({upstream(curve_kind, usd), upstream(curve_kind, libor), s, c},
                              {{.name = "ice-a", .provider_code = "ice"}});
    CHECK(node(g, caps).kind == "latent");
    CHECK(std::ranges::any_of(g.edges, [&](const auto& e) {
        return e.node == caps && e.input == swaptions && e.role == "shared_surface";
    }));
    derive_states(g, {swaptions});
    CHECK(node(g, caps).state == "starved");
    CHECK(node(g, caps).cause == swaptions);
    CHECK(node(g, view).state == "starved");
}

TEST_CASE("every node runs when nothing is stopped", "[feed_graph]") {
    auto g = audusd();
    derive_states(g, {});
    for (const auto& n : g.nodes)
        CHECK(n.state == "running");
}

TEST_CASE("a stopped upstream starves the surface and every view, each naming its cause",
          "[feed_graph]") {
    auto g = audusd();
    derive_states(g, {spot});
    CHECK(node(g, spot).state == "stopped");
    CHECK(node(g, latent).state == "starved");
    CHECK(node(g, latent).cause == spot);
    CHECK(node(g, bbg_view).state == "starved");
    CHECK(node(g, bbg_view).cause == latent);
    CHECK(node(g, ice_view).cause == latent);
    CHECK(node(g, aud).state == "running");
}

TEST_CASE("a stopped view stops that view only", "[feed_graph]") {
    auto g = audusd();
    derive_states(g, {ice_view});
    CHECK(node(g, ice_view).state == "stopped");
    CHECK(node(g, bbg_view).state == "running");
    CHECK(node(g, latent).state == "running");
}

TEST_CASE("a stopped source starves its own upstreams and views only", "[feed_graph]") {
    auto g = audusd();
    derive_states(g, {"ice-a"});
    CHECK(node(g, ice_view).state == "starved");
    CHECK(node(g, ice_view).cause == "ice-a");
    CHECK(node(g, bbg_view).state == "running");
    CHECK(node(g, latent).state == "running");
}

TEST_CASE("a stopped node keeps its own reason when its input stops too", "[feed_graph]") {
    auto g = audusd();
    derive_states(g, {spot, latent});
    CHECK(node(g, latent).state == "stopped");
    CHECK(node(g, latent).cause.empty());
    CHECK(node(g, ice_view).cause == latent);
}

TEST_CASE("a surface that names a curve no feed publishes is starved on it", "[feed_graph]") {
    auto s = surface();
    s.row.candidate.inputs.quote_curve = "synthetic.nobody.ir.x";
    auto g = build_feed_graph({upstream(spot_kind, spot), upstream(curve_kind, aud), s}, {});
    derive_states(g, {});
    CHECK(node(g, latent).state == "starved");
    CHECK(node(g, latent).cause == "synthetic.nobody.ir.x");
}

TEST_CASE("the part of the graph around a node holds its upstreams and downstreams",
          "[feed_graph]") {
    const auto g = ores::synthetic::service::around(audusd(), latent);
    const auto names = [&g] {
        std::set<std::string> out;
        for (const auto& n : g.nodes)
            out.insert(n.name);
        return out;
    }();
    CHECK(names.contains(spot));
    CHECK(names.contains(usd));
    CHECK(names.contains(ice_view));
    CHECK(names.contains("bloomberg-a"));
    CHECK(ores::synthetic::service::around(audusd(), "synthetic.nobody").nodes.empty());
}

TEST_CASE("a surface that reads itself is starved on the cycle, not running", "[feed_graph]") {
    auto s = surface();
    s.row.candidate.inputs.spot = latent;
    auto g = build_feed_graph({upstream(curve_kind, aud), upstream(curve_kind, usd), s}, {});
    derive_states(g, {});
    CHECK(node(g, latent).state == "starved");
    CHECK(node(g, latent).cause == latent);
}

TEST_CASE("an edge read twice is kept once", "[feed_graph]") {
    auto g = build_feed_graph({upstream(spot_kind, spot), upstream(spot_kind, spot)},
                              {{.name = "bloomberg-a", .provider_code = "bloomberg"}});
    CHECK(std::ranges::count_if(g.edges, [](const auto& e) { return e.node == spot; }) == 1);
}

TEST_CASE("a surface holding a diagnostic is failing, and starves its views on it",
          "[feed_graph]") {
    auto g = audusd();
    derive_states(g, {}, {{latent, "no market: curve:USD"}});
    CHECK(node(g, latent).state == "failing");
    CHECK(node(g, latent).reason == "no market: curve:USD");
    CHECK(node(g, ice_view).state == "starved");
    CHECK(node(g, ice_view).cause == latent);
}

TEST_CASE("a stopped or starved node is not failing, whatever it holds", "[feed_graph]") {
    auto g = audusd();
    derive_states(g, {spot}, {{latent, "no market: spot"}, {spot, "a diagnostic"}});
    CHECK(node(g, spot).state == "stopped");
    CHECK(node(g, latent).state == "starved");
    CHECK(node(g, latent).cause == spot);
}

TEST_CASE("a stopped node says who stopped it and why", "[feed_graph]") {
    auto g = audusd();
    derive_states(g, {spot}, {}, {{spot, "Stopped by alice (common.other): a test."}});
    CHECK(node(g, spot).reason == "Stopped by alice (common.other): a test.");
}

TEST_CASE("the journal says a diagnostic once raised, its clearing, and each state change",
          "[feed_graph]") {
    std::vector<std::string> said;
    ores::synthetic::service::feed_node_journal journal(
        [&said](const std::string& node, std::string_view level, const std::string& message) {
            said.push_back(node + "|" + std::string(level) + "|" + message);
        });
    journal.raise(latent, "no market: curve:USD");
    journal.raise(latent, "no market: curve:USD");
    CHECK(journal.diagnostics().at(latent) == "no market: curve:USD");
    journal.clear(latent);
    journal.clear(latent);
    CHECK(journal.diagnostics().empty());
    REQUIRE(said.size() == 2);
    CHECK(said[0] == latent + "|warn|Failing: no market: curve:USD");
    CHECK(said[1] == latent + "|info|Produces again.");

    said.clear();
    auto before = audusd();
    derive_states(before, {});
    auto after = audusd();
    derive_states(after, {ice_view});
    journal.say_changes(before, after);
    REQUIRE(said.size() == 1);
    CHECK(said[0].starts_with(ice_view + "|warn|Now stopped"));
}

TEST_CASE("a graph less the latent provider holds no latent node and no edge to one",
          "[feed_graph]") {
    const auto g = ores::synthetic::service::without_provider(audusd(), "latent");
    CHECK(std::ranges::none_of(g.nodes, [](const auto& n) { return n.name == latent; }));
    CHECK(std::ranges::none_of(
        g.edges, [](const auto& e) { return e.node == latent || e.input == latent; }));
    CHECK(std::ranges::any_of(g.nodes, [](const auto& n) { return n.name == ice_view; }));
}

TEST_CASE("a view starved by its latent surface does not name it to a tenant", "[feed_graph]") {
    auto g = audusd();
    derive_states(g, {latent});
    const auto shown = ores::synthetic::service::without_provider(std::move(g), "latent");
    const auto view = std::ranges::find(shown.nodes, ice_view, &feed_graph_node::name);
    REQUIRE(view != shown.nodes.end());
    CHECK(view->state == "starved");
    CHECK(view->cause.empty());
    CHECK(view->reason.find(latent) == std::string::npos);
}

namespace {

using ores::synthetic::service::derived_graph_source;
using ores::synthetic::service::node_of_series;

const std::string ir_vol = "derived-ir-vol";
const std::string fx_vol = "derived-fx-vol";
const std::string usd_5y_uri = "oresmd://ir/USD?type=fixing&index=cmb&name=UST&tenor=5Y";
const std::string usd_5y = usd_5y_uri + " (ustreasury)";
const std::string usd_swaptions = "oresmd://ir/USD?type=series&instrument=swaption&quote=rate_nvol";
const std::string audusd_options =
    "oresmd://fx/AUD?type=series&instrument=fx_option&quote=rate_lnvol&ccy=USD";

std::vector<derived_graph_source> derived_sources(std::string note = {}) {
    return {
        {.name = fx_vol,
         .provider_code = "orestudio",
         .asset_class = "fx",
         .instrument = "fx_option"},
        {.name = ir_vol,
         .provider_code = "orestudio",
         .asset_class = "ir",
         .instrument = "swaption",
         .note = std::move(note),
         .inputs = {
             {.name = usd_5y, .role = "term_fixing", .stored = true, .provider_code = "ustreasury"},
             {.name = usd, .role = "curve_process"}}}};
}

feed_graph with_derived(std::string note = {}) {
    return build_feed_graph({upstream(spot_kind, spot),
                             upstream(curve_kind, aud),
                             upstream(curve_kind, usd),
                             surface()},
                            {{.name = "bloomberg-a", .provider_code = "bloomberg"},
                             {.name = "ice-a", .provider_code = "ice"}},
                            derived_sources(std::move(note)));
}

const feed_graph_node& node_named(const feed_graph& g, const std::string& name) {
    const auto found = std::ranges::find(g.nodes, name, &feed_graph_node::name);
    REQUIRE(found != g.nodes.end());
    return *found;
}

}

TEST_CASE("a derived source is a node that reads its stored series and its curve's process",
          "[feed_graph]") {
    auto g = with_derived();
    derive_states(g, {});

    CHECK(node_named(g, ir_vol).kind == "derived");
    CHECK(node_named(g, ir_vol).state == "running");
    CHECK(node_named(g, usd_5y).kind == "stored");
    CHECK(node_named(g, usd_5y).provider_code == "ustreasury");
    CHECK(node_named(g, usd_5y).state == "running");
    CHECK(std::ranges::any_of(g.edges, [](const auto& e) {
        return e.node == ir_vol && e.input == usd_5y && e.role == "term_fixing";
    }));
    CHECK(std::ranges::any_of(g.edges, [](const auto& e) {
        return e.node == ir_vol && e.input == usd && e.role == "curve_process";
    }));
}

TEST_CASE("a stopped curve does not starve the source that reads its process", "[feed_graph]") {
    auto g = with_derived();
    derive_states(g, {usd});

    CHECK(node_named(g, usd).state == "stopped");
    CHECK(node_named(g, ir_vol).state == "running");
}

TEST_CASE("a derived source that cannot serve fails with what stops it", "[feed_graph]") {
    auto g = with_derived();
    derive_states(g, {}, {{ir_vol, "The market data service has not accepted its announce."}});

    CHECK(node_named(g, ir_vol).state == "failing");
    CHECK(node_named(g, ir_vol).reason == "The market data service has not accepted its announce.");
}

TEST_CASE("a derived source that runs keeps the note of what it waits for", "[feed_graph]") {
    auto g = with_derived("It waits for the UST fixings of USD.");
    derive_states(g, {});

    CHECK(node_named(g, ir_vol).state == "running");
    CHECK(node_named(g, ir_vol).reason == "It waits for the UST fixings of USD.");
}

TEST_CASE("the part around a derived source holds its inputs and no other feed", "[feed_graph]") {
    auto g = with_derived();
    derive_states(g, {});
    const auto part = ores::synthetic::service::around(g, ir_vol);

    CHECK(std::ranges::any_of(part.nodes, [](const auto& n) { return n.name == usd_5y; }));
    CHECK(std::ranges::any_of(part.nodes, [](const auto& n) { return n.name == usd; }));
    CHECK(std::ranges::none_of(part.nodes, [](const auto& n) { return n.name == fx_vol; }));
}

TEST_CASE("a vendor's option series is made by that vendor's view of the pair", "[feed_graph]") {
    const auto g = with_derived();

    CHECK(node_of_series(g, derived_sources(), audusd_options, "ice") == ice_view);
    CHECK(node_of_series(g, derived_sources(), audusd_options, "bloomberg") == bbg_view);
}

TEST_CASE("a series of a derived source is made by the source of its asset class", "[feed_graph]") {
    const auto g = with_derived();

    CHECK(node_of_series(g, derived_sources(), usd_swaptions, "orestudio") == ir_vol);
    CHECK(node_of_series(g, derived_sources(), audusd_options, "orestudio") == fx_vol);
}

TEST_CASE("a series no node makes answers no node", "[feed_graph]") {
    const auto g = with_derived();

    CHECK(node_of_series(g, derived_sources(), usd_swaptions, "tradeweb").empty());
    CHECK(node_of_series(g, derived_sources(), usd_5y_uri, "orestudio").empty());
    CHECK(node_of_series(g, derived_sources(), "not an address", "orestudio").empty());
    CHECK(node_of_series(g, derived_sources(), "oresmd://fx", "orestudio").empty());
}

TEST_CASE("a series two sources read is one stored node, and two providers' series are two",
          "[feed_graph]") {
    auto sources = derived_sources();
    sources.push_back(
        {.name = "derived-ir-vol-b",
         .provider_code = "orestudio",
         .asset_class = "ir",
         .instrument = "swaption",
         .inputs = {
             {.name = usd_5y, .role = "term_fixing", .stored = true, .provider_code = "ustreasury"},
             {.name = usd_5y_uri + " (tradeweb)",
              .role = "term_fixing",
              .stored = true,
              .provider_code = "tradeweb"}}});
    auto g = build_feed_graph({}, {}, sources);
    derive_states(g, {});

    CHECK(std::ranges::count(g.nodes, usd_5y, &feed_graph_node::name) == 1);
    CHECK(node_named(g, usd_5y_uri + " (tradeweb)").provider_code == "tradeweb");
    CHECK(std::ranges::all_of(g.nodes, [](const auto& n) { return n.state == "running"; }));
}

TEST_CASE("the derived interest rate source reads its terms and the curve of each currency",
          "[feed_graph]") {
    using ores::synthetic::service::derived_ir_graph_source;
    ores::synthetic::domain::ir_curve_generation_config curve;
    curve.source_name = usd;
    curve.currency_code = "USD";
    curve.role = "discount";
    curve.rate_source = "process";
    curve.enabled = true;
    const std::vector<ores::synthetic::domain::ir_curve_generation_config> curves{curve};

    const auto source = derived_ir_graph_source(
        {.name = ir_vol,
         .provider_code = "orestudio",
         .terms =
             {{.ccy = "USD", .term = "5Y", .uri = usd_5y_uri, .provider_code = "ustreasury"},
              {.ccy = "CHF", .term = "5Y", .uri = "oresmd://ir/CHF?t=5Y", .provider_code = "snb"}},
         .waiting = {{"JPY", "JGB"}}},
        curves);

    REQUIRE(source.inputs.size() == 3);
    CHECK(source.inputs[0].name == usd_5y);
    CHECK(source.inputs[0].stored);
    CHECK(source.inputs[1].name == "oresmd://ir/CHF?t=5Y (snb)");
    CHECK(source.inputs[2].name == usd);
    CHECK(source.inputs[2].role == "curve_process");
    CHECK_FALSE(source.inputs[2].stored);
    CHECK(source.note == "It waits for the JGB fixings of JPY, which the store does not hold yet.");
    CHECK(source.asset_class == "ir");
}

TEST_CASE("the derived FX source says that the graph lists none of its inputs", "[feed_graph]") {
    const auto source =
        ores::synthetic::service::derived_fx_graph_source("derived-fx-vol", "orestudio");
    auto g = build_feed_graph({}, {}, {source});
    derive_states(g, {});

    CHECK(source.inputs.empty());
    CHECK(node_named(g, "derived-fx-vol").state == "running");
    CHECK(node_named(g, "derived-fx-vol").reason.starts_with("It reads the daily levels"));
}

TEST_CASE("the latent nodes are the spots, the curves and the surfaces, each with its state",
          "[feed_graph]") {
    using ores::synthetic::service::latent_nodes_of;
    auto expected_curve = upstream(curve_kind, usd);
    expected_curve.row.candidate.enabled = true;
    expected_curve.row.candidate.auto_start = true;
    expected_curve.container_found = true;
    expected_curve.container_enabled = true;
    auto index = upstream(curve_kind, "synthetic.cme.ir.yield_curve.sofr.usd.1m");
    index.row.candidate.derived = {.curve_code = usd};
    const std::vector<feed_start_target> targets{
        upstream(spot_kind, spot), upstream(curve_kind, aud), expected_curve, surface(), index};
    auto g = build_feed_graph(targets, {{.name = "bloomberg-a", .provider_code = "bloomberg"}});
    derive_states(g, {spot});

    const auto nodes = latent_nodes_of(targets, g);
    REQUIRE(nodes.size() == 4);
    CHECK(nodes[0].name == spot);
    CHECK(nodes[0].kind == "fx_spot");
    CHECK(nodes[0].state == "stopped");
    CHECK_FALSE(nodes[0].reason.empty());
    CHECK(nodes[1].name == aud);
    CHECK(nodes[1].kind == "ir_curve");
    CHECK(nodes[1].state == "running");
    CHECK_FALSE(nodes[1].expected);
    CHECK(nodes[2].name == usd);
    CHECK(nodes[2].expected);
    CHECK(nodes[3].name == latent);
    CHECK(nodes[3].kind == "fx_vol_surface");
    CHECK(nodes[3].state == "starved");

    const std::vector<feed_start_target> one_more{upstream(spot_kind, "not.in.the.graph")};
    CHECK(latent_nodes_of(one_more, g).empty());
}
