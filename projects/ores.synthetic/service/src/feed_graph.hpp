/* -*- mode: c++; tab-width: 4; indent-tabs-mode: nil; c-basic-offset: 4 -*-
 *
 * Copyright (C) 2026 Marco Craveiro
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
#ifndef ORES_SYNTHETIC_SERVICE_FEED_GRAPH_HPP
#define ORES_SYNTHETIC_SERVICE_FEED_GRAPH_HPP

#include "feed_kind_registry.hpp"
#include "ores.synthetic.api/feeds/derived_ir_vol.hpp"
#include "ores.synthetic.api/feeds/fx_vol_surface_feed.hpp"
#include "ores.synthetic.api/feeds/ir_curve_template_resolver.hpp"
#include "ores.synthetic.api/feeds/swaption_vol_surface_feed.hpp"
#include "ores.synthetic.api/messaging/feed_config_protocol.hpp"
#include <algorithm>
#include <functional>
#include <map>
#include <optional>
#include <set>
#include <span>
#include <string>
#include <string_view>
#include <tuple>
#include <utility>
#include <vector>

namespace ores::synthetic::service {

/** @brief The kinds of node of the feed graph, as the graph's read spells them. */
namespace node_kind {
inline constexpr std::string_view source = "source";
inline constexpr std::string_view upstream = "upstream";
inline constexpr std::string_view latent = "latent";
inline constexpr std::string_view view = "view";
inline constexpr std::string_view derived = "derived";
inline constexpr std::string_view stored = "stored";
}

/** @brief The roles of an input a derived source reads, as the graph's read spells them. */
namespace edge_role {
inline constexpr std::string_view term_fixing = "term_fixing";
inline constexpr std::string_view curve_process = "curve_process";
}

/** @brief The states of a node of the feed graph, as the graph's read spells them. */
namespace node_state {
inline constexpr std::string_view running = "running";
inline constexpr std::string_view stopped = "stopped";
inline constexpr std::string_view starved = "starved";
inline constexpr std::string_view failing = "failing";
}

/**
 * @brief The synthetic feed graph: its nodes, each named by the naming scheme, and its edges, each
 * a node and one input it reads.
 *
 * See doc/knowledge/architecture/synthetic_feed_graph.org.
 */
struct feed_graph final {
    std::vector<ores::synthetic::messaging::feed_graph_node> nodes;
    std::vector<ores::synthetic::messaging::feed_graph_edge> edges;
};

/** @brief One simulated source the service serves: its name and its provider. */
struct graph_source final {
    std::string name;
    std::string provider_code;
};

/**
 * @brief The name of the node of a stored series: its address and, in brackets, its provider.
 *
 * Several providers publish a series of one address, so the address alone would make one node
 * of two series.
 */
inline std::string stored_node_name(std::string_view uri, std::string_view provider_code) {
    return std::string(uri) + " (" + std::string(provider_code) + ")";
}

/** @brief One input a derived source reads: a feed of the graph, or a series the store holds. */
struct derived_graph_input final {
    /// A feed's source name, or the node name of a stored series.
    std::string name;
    std::string role;
    /// Whether the input is a series the store holds, which becomes a node of its own.
    bool stored = false;
    /// The provider that publishes a stored series.
    std::string provider_code;
};

/**
 * @brief One derived source the service runs: a source that makes its quotes from stored
 * values and not from a process of its own.
 */
struct derived_graph_source final {
    std::string name;
    std::string provider_code;
    /// The asset class of the series it writes, as an address spells it: fx or ir.
    std::string asset_class;
    /// The instrument of the series it writes, as an address spells it.
    std::string instrument;
    /// What a person reads beside the state of a source that runs; empty when nothing is to say.
    std::string note;
    std::vector<derived_graph_input> inputs;
};

/** @brief What the derived FX source says beside its state: the graph lists none of its inputs. */
inline constexpr std::string_view derived_fx_note =
    "It reads the daily levels of each pair from the store, which the graph does not list.";

/** @brief The derived FX source as the graph reads it. */
inline derived_graph_source derived_fx_graph_source(std::string name, std::string provider_code) {
    return {.name = std::move(name),
            .provider_code = std::move(provider_code),
            .asset_class = "fx",
            .instrument = "fx_option",
            .note = std::string(derived_fx_note)};
}

/** @brief What the derived interest rate source last read of the store, with its names. */
struct derived_ir_reading final {
    std::string name;
    std::string provider_code;
    std::vector<ores::synthetic::feed::derived_ir_term_source> terms;
    /// The currencies that wait for a government curve the store does not hold, by curve.
    std::vector<std::pair<std::string, std::string>> waiting;
};

/**
 * @brief The derived interest rate source as the graph reads it: the term fixing series it
 * reads, the curve whose process each of their currencies moves by, and what it waits for.
 */
inline derived_graph_source derived_ir_graph_source(
    const derived_ir_reading& reading,
    std::span<const ores::synthetic::domain::ir_curve_generation_config> curves) {
    derived_graph_source source{.name = reading.name,
                                .provider_code = reading.provider_code,
                                .asset_class = "ir",
                                .instrument = "swaption"};
    std::set<std::string> currencies;
    for (const auto& term : reading.terms) {
        source.inputs.push_back({.name = stored_node_name(term.uri, term.provider_code),
                                 .role = std::string(edge_role::term_fixing),
                                 .stored = true,
                                 .provider_code = term.provider_code});
        currencies.insert(term.ccy);
    }
    for (const auto& ccy : currencies)
        if (const auto* curve = ores::synthetic::feed::process_curve_of(curves, ccy))
            source.inputs.push_back(
                {.name = curve->source_name, .role = std::string(edge_role::curve_process)});
    for (const auto& [ccy, curve] : reading.waiting)
        source.note += (source.note.empty() ? "" : " ") + std::string("It waits for the ") + curve +
                       " fixings of " + ccy + ", which the store does not hold yet.";
    return source;
}

/**
 * @brief The graph of the system collections' feeds and the sources that publish them.
 *
 * An upstream is a spot or curve feed, and reads the sources of its collection's provider. A
 * latent surface reads its spot and its two curves, by the names its config stores. A view is
 * one contributor's quotes of a surface, and reads the surface and its provider's sources. An
 * input a node names that is no node of the graph stays an edge, so the node starves on it.
 * A derived source reads series the store holds, each a stored node, and the feeds whose
 * configuration it reads.
 */
inline feed_graph build_feed_graph(const std::vector<feed_start_target>& targets,
                                   const std::vector<graph_source>& sources,
                                   const std::vector<derived_graph_source>& derived = {}) {
    namespace msg = ores::synthetic::messaging;
    using ores::synthetic::feed::fx_option_view_name;
    using ores::synthetic::feed::swaption_view_name;

    feed_graph out;
    std::map<std::string, std::vector<std::string>> sources_of;
    for (const auto& source : sources) {
        out.nodes.push_back({.name = source.name,
                             .kind = std::string(node_kind::source),
                             .provider_code = source.provider_code});
        sources_of[source.provider_code].push_back(source.name);
    }
    const auto edge = [&out](const std::string& node, const std::string& input, std::string role) {
        if (!input.empty())
            out.edges.push_back({.node = node, .input = input, .role = std::move(role)});
    };
    const auto source_edges = [&](const std::string& node, const std::string& provider) {
        if (const auto found = sources_of.find(provider); found != sources_of.end())
            for (const auto& source : found->second)
                edge(node, source, "source");
    };

    for (const auto& d : derived) {
        out.nodes.push_back({.name = d.name,
                             .kind = std::string(node_kind::derived),
                             .provider_code = d.provider_code,
                             .reason = d.note});
        for (const auto& input : d.inputs) {
            if (input.stored)
                out.nodes.push_back({.name = input.name,
                                     .kind = std::string(node_kind::stored),
                                     .provider_code = input.provider_code});
            edge(d.name, input.name, input.role);
        }
    }

    for (const auto& target : targets) {
        if (!target.container_is_system)
            continue;
        const auto& c = target.row.candidate;
        if (c.derived) {
            // A derived index reads its currency's overnight curve, so it is a view of
            // that curve rather than an upstream with nothing above it.
            out.nodes.push_back({.name = c.source_name,
                                 .kind = std::string(node_kind::view),
                                 .provider_code = target.container_provider_code,
                                 .feed_config_id = c.feed_config_id});
            edge(c.source_name, c.derived->curve_code, "curve");
            source_edges(c.source_name, target.container_provider_code);
            continue;
        }
        // A surface its vendors hold is a latent node, whose views are what they quote.
        if (!target.row.kind->held_by_adapters) {
            out.nodes.push_back({.name = c.source_name,
                                 .kind = std::string(node_kind::upstream),
                                 .provider_code = target.container_provider_code,
                                 .feed_config_id = c.feed_config_id});
            source_edges(c.source_name, target.container_provider_code);
            continue;
        }
        out.nodes.push_back({.name = c.source_name,
                             .kind = std::string(node_kind::latent),
                             .provider_code = target.container_provider_code,
                             .feed_config_id = c.feed_config_id});
        edge(c.source_name, c.inputs.spot, "spot");
        edge(c.source_name, c.inputs.base_curve, "base_curve");
        edge(c.source_name, c.inputs.quote_curve, "quote_curve");
        for (const auto& [contributor, view] : c.views) {
            std::string name = view.source_name;
            if (name.empty() && c.fx_pair)
                name = fx_option_view_name(view.provider_code, c.fx_pair->first, c.fx_pair->second);
            else if (name.empty() && !c.swaption_points.empty())
                name = swaption_view_name(view.provider_code, c.swaption_points.front().currency);
            if (name.empty())
                continue;
            out.nodes.push_back({.name = name,
                                 .kind = std::string(node_kind::view),
                                 .provider_code = view.provider_code,
                                 .feed_config_id = view.view_id});
            edge(name, c.source_name, "surface");
            source_edges(name, view.provider_code);
        }
    }
    std::ranges::sort(out.nodes, {}, &msg::feed_graph_node::name);
    const auto [first, last] = std::ranges::unique(out.nodes, {}, &msg::feed_graph_node::name);
    out.nodes.erase(first, last);
    const auto key = [](const auto& e) {
        return std::tie(e.node, e.input);
    };
    std::ranges::sort(out.edges, [&key](const auto& a, const auto& b) { return key(a) < key(b); });
    const auto [efirst, elast] = std::ranges::unique(
        out.edges, [&key](const auto& a, const auto& b) { return key(a) == key(b); });
    out.edges.erase(efirst, elast);
    return out;
}

/**
 * @brief Derives every node's state by the graph's rule.
 *
 * A node is stopped when an operator stopped it, starved when an input does not run, failing
 * when it holds a diagnostic, and running otherwise, in that precedence: a stopped node keeps its
 * own reason, and a failing node produces nothing, so it starves the nodes below it. A starved node
 * names the first input, in edge order, that does not run, and says that input's own state and
 * reason, so the chain reads back to the first cause. An input that is no node of the graph does
 * not run. The graph has no cycles, because every edge points to a kind that comes before it.
 * A derived source reads the parameters of a curve's process and not the curve's ticks, so that
 * input starves nothing: the source serves while the curve is stopped.
 */
inline void derive_states(feed_graph& graph,
                          const std::set<std::string>& stopped,
                          const std::map<std::string, std::string>& diagnostics = {},
                          const std::map<std::string, std::string>& stop_reasons = {}) {
    std::map<std::string, std::size_t> index;
    for (std::size_t i = 0; i < graph.nodes.size(); ++i)
        index.emplace(graph.nodes[i].name, i);
    std::map<std::string, std::vector<std::string>> inputs;
    for (const auto& e : graph.edges)
        if (e.role != edge_role::curve_process)
            inputs[e.node].push_back(e.input);

    std::set<std::string> done;
    const auto resolve = [&](const auto& self, std::size_t i) -> void {
        auto& node = graph.nodes[i];
        if (done.contains(node.name))
            return;
        done.insert(node.name);
        if (stopped.contains(node.name)) {
            node.state = node_state::stopped;
            const auto said = stop_reasons.find(node.name);
            node.reason = said == stop_reasons.end() ? "An operator stopped it." : said->second;
            return;
        }
        for (const auto& input : inputs[node.name]) {
            const auto found = index.find(input);
            if (found == index.end()) {
                node.state = node_state::starved;
                node.cause = input;
                node.reason = "It reads " + input + ", which no feed of the graph publishes.";
                return;
            }
            self(self, found->second);
            const auto& upstream = graph.nodes[found->second];
            // An input still being resolved closes a cycle, which a sound graph never has: the
            // node starves on it, so the bad config shows rather than reads as running.
            if (upstream.state.empty()) {
                node.state = node_state::starved;
                node.cause = input;
                node.reason = "It reads " + input + ", which reads it back: the graph has a cycle.";
                return;
            }
            if (upstream.state != node_state::running) {
                node.state = node_state::starved;
                node.cause = input;
                node.reason = input + " is " + upstream.state + ": " + upstream.reason;
                return;
            }
        }
        if (const auto found = diagnostics.find(node.name); found != diagnostics.end()) {
            node.state = node_state::failing;
            node.reason = found->second;
            return;
        }
        node.state = node_state::running;
    };
    for (std::size_t i = 0; i < graph.nodes.size(); ++i)
        resolve(resolve, i);
}

/** @brief The provider of the latent surfaces, which no tenant reads. */
inline constexpr std::string_view latent_provider = "latent";

/**
 * @brief The graph less one provider's nodes and every edge that touches one of them.
 *
 * A node that stays may be starved by one that goes, as a vendor view is by its latent surface,
 * so its cause and reason, which name the node that went, are said without the name.
 */
inline feed_graph without_provider(feed_graph graph, std::string_view provider_code) {
    std::set<std::string> gone;
    for (const auto& n : graph.nodes)
        if (n.provider_code == provider_code)
            gone.insert(n.name);
    std::erase_if(graph.nodes, [&gone](const auto& n) { return gone.contains(n.name); });
    std::erase_if(graph.edges, [&gone](const auto& e) {
        return gone.contains(e.node) || gone.contains(e.input);
    });
    for (auto& n : graph.nodes)
        if (gone.contains(n.cause)) {
            n.cause.clear();
            n.reason = "An input the installation keeps to itself does not run.";
        }
    return graph;
}

/** @brief An address of the market data store, read as far as the graph needs it. */
struct series_address final {
    /// The asset class: fx or ir.
    std::string asset_class;
    /// What the address is about: a currency.
    std::string subject;
    std::map<std::string, std::string, std::less<>> fields;
};

/** @brief The parts of an address; no value when the text is no address of the store. */
inline std::optional<series_address> read_series_address(std::string_view uri) {
    constexpr std::string_view scheme = "oresmd://";
    if (!uri.starts_with(scheme))
        return std::nullopt;
    uri.remove_prefix(scheme.size());
    const auto slash = uri.find('/');
    const auto query = uri.find('?');
    if (slash == std::string_view::npos || query == std::string_view::npos || query < slash)
        return std::nullopt;
    series_address out{.asset_class = std::string(uri.substr(0, slash)),
                       .subject = std::string(uri.substr(slash + 1, query - slash - 1))};
    auto rest = uri.substr(query + 1);
    while (!rest.empty()) {
        const auto amp = rest.find('&');
        const auto pair = rest.substr(0, amp);
        if (const auto eq = pair.find('='); eq != std::string_view::npos)
            out.fields.emplace(pair.substr(0, eq), pair.substr(eq + 1));
        rest = amp == std::string_view::npos ? std::string_view{} : rest.substr(amp + 1);
    }
    return out;
}

/**
 * @brief The node of the graph that makes a stored series, or an empty name when none does.
 *
 * A vendor's quotes of an FX volatility surface are made by that vendor's view of the pair. A
 * series of a derived source is made by the source of its provider, its asset class and its
 * instrument. Every other series is made by no node the graph can name from the address alone.
 */
inline std::string node_of_series(const feed_graph& graph,
                                  const std::vector<derived_graph_source>& derived,
                                  std::string_view uri,
                                  std::string_view provider_code) {
    const auto address = read_series_address(uri);
    if (!address)
        return {};
    const auto field = [&address](std::string_view key) {
        const auto found = address->fields.find(key);
        return found == address->fields.end() ? std::string() : found->second;
    };
    const auto instrument = field("instrument");
    const auto quote = field("ccy");
    if (address->asset_class == "fx" && instrument == "fx_option" && !quote.empty()) {
        const auto view =
            ores::synthetic::feed::fx_option_view_name(provider_code, address->subject, quote);
        if (std::ranges::contains(
                graph.nodes, view, &ores::synthetic::messaging::feed_graph_node::name))
            return view;
    }
    for (const auto& d : derived)
        if (d.provider_code == provider_code && d.asset_class == address->asset_class &&
            d.instrument == instrument)
            return d.name;
    return {};
}

/**
 * @brief The part of the graph around one node: the node, every node it reads directly or
 * through others, every node that reads it directly or through others, and the edges among them.
 * An empty graph when no node has that name, which a caller must not read as a graph of stopped
 * nodes.
 */
inline feed_graph around(const feed_graph& graph, const std::string& name) {
    const auto known =
        std::ranges::find(graph.nodes, name, &ores::synthetic::messaging::feed_graph_node::name);
    if (known == graph.nodes.end())
        return {};
    std::set<std::string> kept{name};
    const auto walk = [&](bool up) {
        std::vector<std::string> todo{name};
        std::set<std::string> seen{name};
        while (!todo.empty()) {
            const auto at = todo.back();
            todo.pop_back();
            for (const auto& e : graph.edges) {
                const auto& from = up ? e.node : e.input;
                const auto& to = up ? e.input : e.node;
                if (from == at && seen.insert(to).second) {
                    todo.push_back(to);
                    kept.insert(to);
                }
            }
        }
    };
    walk(true);
    walk(false);
    feed_graph out;
    for (const auto& n : graph.nodes)
        if (kept.contains(n.name))
            out.nodes.push_back(n);
    for (const auto& e : graph.edges)
        if (kept.contains(e.node) && kept.contains(e.input))
            out.edges.push_back(e);
    return out;
}

}

#endif
