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
#ifndef ORES_MARKETDATA_SERVICE_APP_HEALTH_PROPAGATION_HPP
#define ORES_MARKETDATA_SERVICE_APP_HEALTH_PROPAGATION_HPP

#include "ores.marketdata.service/app/build_health.hpp"
#include "ores.marketdata.service/export.hpp"
#include <span>
#include <string>
#include <string_view>
#include <vector>

namespace ores::marketdata::service::app {

/**
 * @brief One produced object as the propagation reads it.
 *
 * The inputs are the identifiers of the produced objects the object reads. An
 * identifier that names no object of the set is an input that was not built.
 */
struct health_node final {
    std::string id;
    std::string name;
    /// Whether the object has a build. An object with none has no measure.
    bool built = true;
    /// The measures of the object's own build.
    std::vector<build_measure> measures;
    std::vector<std::string> inputs;
};

/**
 * @brief The measure an object that was not built is the source of.
 */
inline constexpr std::string_view not_built_measure = "not_built";

/**
 * @brief A fault an object takes from an object it reads, with where it arose.
 *
 * The source is the object in which the fault arose and not the nearest input,
 * so a person opens the object to repair. The chain is the shortest path from
 * the object to the source: it starts at the input the object reads and ends at
 * the source.
 */
struct inherited_issue final {
    std::string source_id;
    std::string source_name;
    /// The measure of the source that is not green, or not_built.
    std::string measure;
    health_grade grade{health_grade::amber};
    std::vector<std::string> chain;

    friend bool operator==(const inherited_issue&, const inherited_issue&) = default;
};

/**
 * @brief The two grades of one object, and the issues it inherits.
 *
 * The own grade answers whether the object's own build is good. The effective
 * grade answers whether a person can trust the object: it is the worse of the
 * own grade and the grade of every issue the object inherits.
 */
struct effective_health final {
    std::string id;
    health_grade own{health_grade::green};
    health_grade effective{health_grade::green};
    std::vector<inherited_issue> inherited;
    /// Whether the object reads itself through its inputs.
    bool in_cycle = false;

    /**
     * @brief Whether the object is at fault only through what it reads.
     *
     * A view counts a fault once, under the object in which it arose, and
     * marks an object for which this holds as inherited.
     */
    [[nodiscard]] bool inherited_only() const {
        return own == health_grade::green && effective != health_grade::green;
    }
};

/**
 * @brief The health of every object of a set, and the cycles among them.
 */
struct health_propagation final {
    /// One entry for each node, in the order the nodes were given.
    std::vector<effective_health> objects;
    /// Each group of objects that read one another, as sorted identifiers.
    std::vector<std::vector<std::string>> cycles;
};

/**
 * @brief Carries the faults of each object to every object that reads it.
 *
 * An object is a source when a measure of its own build is not green, or when
 * it was not built, which is red. Every object that reaches a source through
 * its inputs, at any depth, inherits one issue for each such measure. A cycle
 * among the inputs ends the walk where it closes, and is reported.
 *
 * The identifier of each node is its own: a set that names one identifier
 * twice is refused, because a reader of that identifier could mean either.
 *
 * The walk starts once from each object, so its cost grows with the square of
 * the set. It is meant for the produced objects of one tenant, which are
 * counted in hundreds.
 *
 * @throws std::invalid_argument when two nodes state one identifier.
 */
ORES_MARKETDATA_SERVICE_EXPORT health_propagation
propagate_health(std::span<const health_node> nodes);

}

#endif
