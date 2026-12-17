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
#ifndef ORES_SYNTHETIC_SERVICE_SOURCE_CONTROL_HPP
#define ORES_SYNTHETIC_SERVICE_SOURCE_CONTROL_HPP

#include "feed_graph.hpp"
#include "ores.synthetic.api/feeds/latent_checks.hpp"
#include "ores.synthetic.api/messaging/feed_config_protocol.hpp"
#include <map>
#include <optional>
#include <span>
#include <string>
#include <string_view>
#include <vector>

namespace ores::synthetic::service {

/**
 * @brief A feed node an operator stops by name that is not a source: an upstream spot or curve,
 * a latent surface, or one vendor's view of a surface.
 */
struct feed_node final {
    std::string name;
    std::string kind;
    std::string provider_code;
    bool stopped = false;
};

/** @brief Whether a feed of this kind states latent samples: a spot, a curve or a surface. */
[[nodiscard]] inline bool states_latent_samples(std::string_view feed_kind) {
    return feed_kind == ores::synthetic::feed::latent_spot_kind ||
           feed_kind == ores::synthetic::feed::latent_curve_kind ||
           feed_kind == ores::synthetic::feed::latent_surface_kind ||
           feed_kind == ores::synthetic::feed::latent_swaption_surface_kind ||
           feed_kind == ores::synthetic::feed::latent_cap_floor_surface_kind;
}

/**
 * @brief A node of the feed graph that states latent samples when it runs: a spot, a curve or a
 * surface of the system collections, with the kind its samples have.
 */
struct latent_node final {
    std::string name;
    std::string kind;
    /// The state the graph derives for it: running, stopped, starved or failing.
    std::string state;
    std::string reason;
    /// Its row and its collection are enabled and it starts with the service.
    bool expected = false;
};

/**
 * @brief The feeds that state latent samples when they run, each with the state of its node.
 *
 * A feed with no node in the graph is left out, and so is a derived index: it is a view of
 * its curve, and it states fixings and no latent sample.
 *
 * @param targets The feeds the graph was built from.
 * @param graph That graph, with the state of each node.
 */
[[nodiscard]] inline std::vector<latent_node>
latent_nodes_of(std::span<const feed_start_target> targets, const feed_graph& graph) {
    std::map<std::string, const ores::synthetic::messaging::feed_graph_node*> by_name;
    for (const auto& node : graph.nodes)
        by_name.emplace(node.name, &node);
    std::vector<latent_node> out;
    for (const auto& target : targets) {
        const auto found = by_name.find(target.row.candidate.source_name);
        if (found == by_name.end() || !states_latent_samples(target.row.kind->kind))
            continue;
        const auto& node = *found->second;
        if (node.kind != node_kind::upstream && node.kind != node_kind::latent)
            continue;
        out.push_back({.name = node.name,
                       .kind = target.row.kind->kind,
                       .state = node.state,
                       .reason = node.reason,
                       .expected = target.startable() && target.row.candidate.auto_start});
    }
    return out;
}

/**
 * @brief The nodes of the feed graph an operator stops and starts by name: the simulated sources
 * the service serves, and the upstreams, latent surfaces and vendor views of the system
 * collections.
 *
 * The adapters belong to the service's start up, which builds one for each simulated source of
 * the catalogue; the handler that answers an operator reaches them through this, so it needs
 * neither the catalogue nor the adapters' lifetimes.
 */
class source_control {
public:
    virtual ~source_control() = default;

    /** Every simulated source the service serves, in name order, with its state. */
    [[nodiscard]] virtual std::vector<ores::synthetic::messaging::simulated_source>
    sources() const = 0;

    /** Stops the source's adapter; false when the service serves no source of that name. */
    virtual bool stop(const std::string& source_name) = 0;

    /** Starts the source's adapter again; false when the service serves no source of that name. */
    virtual bool start(const std::string& source_name) = 0;

    /** The node of that name that is not a source, when the graph holds one. */
    [[nodiscard]] virtual std::optional<feed_node> node(const std::string& name) const = 0;

    /** Withholds the node's offers; false when the graph holds no such node. */
    virtual bool stop_node(const std::string& name) = 0;

    /** Offers the node again; false when the graph holds no such node. */
    virtual bool start_node(const std::string& name) = 0;

    /** The feed graph, every node with its state, or the part of it around one node. */
    [[nodiscard]] virtual feed_graph graph(const std::string& around_node) const = 0;

    /** Every node of the graph that states latent samples when it runs, with its state. */
    [[nodiscard]] virtual std::vector<latent_node> latent_nodes() const = 0;

    /** The name of the node that makes a stored series; empty when no node of the graph does. */
    [[nodiscard]] virtual std::string node_of_series(const std::string& uri,
                                                     const std::string& provider_code) const = 0;
};

}

#endif
