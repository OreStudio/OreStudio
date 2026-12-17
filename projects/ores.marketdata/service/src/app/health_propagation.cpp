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
 * this program; if not, write to the Free Software Foundation, Inc., 51 Franklin
 * Street, Fifth Floor, Boston, MA 02110-1301, USA.
 */
#include "ores.marketdata.service/app/health_propagation.hpp"
#include <algorithm>
#include <cstddef>
#include <deque>
#include <map>
#include <optional>
#include <stdexcept>
#include <utility>

namespace ores::marketdata::service::app {

/**
 * @brief The walk's own helpers, in a named namespace because the service's
 * units build into one translation unit.
 */
namespace health_walk {

/// The worst of two grades is the greater, which the order of the grades states.
static_assert(health_grade::green < health_grade::amber && health_grade::amber < health_grade::red);

/// A fault that arises in one object: the measure and its grade.
struct fault final {
    std::string measure;
    health_grade grade{health_grade::amber};
};

/// One object of the walk: a node of the set, or an input that names none.
struct vertex final {
    std::string id;
    std::string name;
    std::vector<fault> faults;
    std::vector<std::size_t> inputs;
};

std::vector<fault> faults_of(const health_node& node) {
    if (!node.built)
        return {{.measure = std::string(not_built_measure), .grade = health_grade::red}};
    std::vector<fault> faults;
    for (const auto& measure : node.measures)
        if (measure.grade != health_grade::green)
            faults.push_back({.measure = measure.code, .grade = measure.grade});
    return faults;
}

/**
 * The vertices of the set. An input that names no node is added as a vertex
 * that was not built, so the objects that read it take a red issue from it.
 */
std::vector<vertex> vertices_of(std::span<const health_node> nodes) {
    std::vector<vertex> vertices;
    std::map<std::string, std::size_t> index_of;
    for (const auto& node : nodes) {
        if (!index_of.emplace(node.id, vertices.size()).second)
            throw std::invalid_argument("two produced objects state the identifier " + node.id);
        vertices.push_back({.id = node.id, .name = node.name, .faults = faults_of(node)});
    }
    for (std::size_t i = 0; i < nodes.size(); ++i) {
        for (const auto& input : nodes[i].inputs) {
            auto found = index_of.find(input);
            if (found == index_of.end()) {
                found = index_of.emplace(input, vertices.size()).first;
                vertices.push_back({.id = input,
                                    .name = input,
                                    .faults = {{.measure = std::string(not_built_measure),
                                                .grade = health_grade::red}}});
            }
            if (std::ranges::find(vertices[i].inputs, found->second) == vertices[i].inputs.end())
                vertices[i].inputs.push_back(found->second);
        }
    }
    return vertices;
}

/**
 * The vertex each reached vertex was reached from, by the shortest path from
 * the start. The start is reached again only when it reads itself.
 */
struct reach final {
    std::vector<std::optional<std::size_t>> from;
    std::vector<std::size_t> order;
    bool returns_to_start = false;
};

reach reach_from(const std::vector<vertex>& vertices, std::size_t start) {
    reach result{.from = std::vector<std::optional<std::size_t>>(vertices.size())};
    std::vector<bool> seen(vertices.size(), false);
    seen[start] = true;
    std::deque<std::size_t> queue{start};
    while (!queue.empty()) {
        const auto at = queue.front();
        queue.pop_front();
        for (const auto next : vertices[at].inputs) {
            if (next == start)
                result.returns_to_start = true;
            if (seen[next])
                continue;
            seen[next] = true;
            result.from[next] = at;
            result.order.push_back(next);
            queue.push_back(next);
        }
    }
    return result;
}

std::vector<std::string> chain_to(const std::vector<vertex>& vertices,
                                  const reach& reached,
                                  std::size_t start,
                                  std::size_t source) {
    std::vector<std::string> chain;
    for (auto at = source; at != start; at = *reached.from[at])
        chain.push_back(vertices[at].id);
    std::ranges::reverse(chain);
    return chain;
}

health_grade worst_of(const std::vector<fault>& faults) {
    health_grade worst = health_grade::green;
    for (const auto& fault : faults)
        worst = std::max(worst, fault.grade);
    return worst;
}

}

health_propagation propagate_health(std::span<const health_node> nodes) {
    const auto vertices = health_walk::vertices_of(nodes);

    health_propagation result;
    result.objects.reserve(nodes.size());
    std::vector<std::vector<std::size_t>> reads(nodes.size());
    for (std::size_t i = 0; i < nodes.size(); ++i) {
        const auto reached = health_walk::reach_from(vertices, i);
        effective_health health{.id = nodes[i].id,
                                .own = health_walk::worst_of(vertices[i].faults),
                                .in_cycle = reached.returns_to_start};
        health.effective = health.own;
        for (const auto source : reached.order) {
            for (const auto& fault : vertices[source].faults) {
                health.effective = std::max(health.effective, fault.grade);
                health.inherited.push_back(
                    {.source_id = vertices[source].id,
                     .source_name = vertices[source].name,
                     .measure = fault.measure,
                     .grade = fault.grade,
                     .chain = health_walk::chain_to(vertices, reached, i, source)});
            }
        }
        reads[i] = reached.order;
        result.objects.push_back(std::move(health));
    }

    std::vector<bool> grouped(nodes.size(), false);
    for (std::size_t i = 0; i < nodes.size(); ++i) {
        if (!result.objects[i].in_cycle || grouped[i])
            continue;
        std::vector<std::string> cycle{nodes[i].id};
        grouped[i] = true;
        for (const auto other : reads[i]) {
            const bool reads_back =
                other < nodes.size() && std::ranges::find(reads[other], i) != reads[other].end();
            if (!reads_back || grouped[other])
                continue;
            grouped[other] = true;
            cycle.push_back(nodes[other].id);
        }
        std::ranges::sort(cycle);
        result.cycles.push_back(std::move(cycle));
    }
    return result;
}

}
