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
#ifndef ORES_SYNTHETIC_SERVICE_LATENT_ROUND_HPP
#define ORES_SYNTHETIC_SERVICE_LATENT_ROUND_HPP

#include "latent_monitor.hpp"
#include <boost/uuid/name_generator_sha1.hpp>
#include <boost/uuid/string_generator.hpp>
#include <boost/uuid/uuid.hpp>
#include <algorithm>
#include <chrono>
#include <cstdint>
#include <map>
#include <set>
#include <span>
#include <stdexcept>
#include <string>
#include <string_view>
#include <vector>

namespace ores::synthetic::service {

/// The identifier of a latent object, derived from its name, so a writer and a reader agree on it.
[[nodiscard]] inline boost::uuids::uuid latent_object_id(std::string_view name) {
    static const boost::uuids::name_generator_sha1 generator(
        boost::uuids::string_generator()("3bfc1619-f24f-444c-b5a9-8612819a6b61"));
    return generator(name.data(), name.size());
}

struct latent_name_row final {
    boost::uuids::uuid object_id;
    std::string name;
    std::string kind;
};

struct latent_coord_row final {
    boost::uuids::uuid object_id;
    std::int16_t coord{};
    std::string label;
};

struct latent_value_row final {
    boost::uuids::uuid object_id;
    std::int16_t coord{};
    std::chrono::system_clock::time_point ts;
    double value{};
};

struct latent_grade_row final {
    boost::uuids::uuid object_id;
    std::string check_code;
    std::chrono::system_clock::time_point ts;
    std::int16_t grade{};
    std::string reason;
};

struct latent_fault_row final {
    boost::uuids::uuid object_id;
    std::string check_code;
    std::chrono::system_clock::time_point ts;
    std::string cell;
};

struct latent_view_row final {
    boost::uuids::uuid object_id;
    std::string view_name;
    std::chrono::system_clock::time_point ts;
    std::int32_t expected{};
    std::int32_t delivered{};
    std::int32_t repeated{};
    double distance{};
    double allowed{};
    ores::analytics::quant::service::contributor_noise_profile profile;
};

/**
 * @brief The rows of one round of the latent record, one vector for each table.
 *
 * The names and the coordinates hold only what the store does not hold yet.
 */
struct latent_round final {
    std::vector<latent_name_row> names;
    std::vector<latent_coord_row> coords;
    std::vector<latent_value_row> values;
    std::vector<latent_grade_row> grades;
    std::vector<latent_fault_row> faults;
    std::vector<latent_view_row> views;
};

/**
 * @brief What the writer knows the store holds: the named objects and the coordinates of each.
 *
 * A round adds what it states for the first time. A round that is not written leaves the
 * knowledge ahead of the store, so the writer forgets it and loads it again.
 */
struct latent_known final {
    std::set<boost::uuids::uuid> named;
    std::map<boost::uuids::uuid, std::map<std::string, std::int16_t, std::less<>>> coords;
};

/// The coordinate of a label of an object, given the next number of the object when it is new.
[[nodiscard]] inline std::int16_t latent_coord_of(latent_known& known,
                                                  const boost::uuids::uuid& object_id,
                                                  const std::string& label,
                                                  std::vector<latent_coord_row>& added) {
    auto& labels = known.coords[object_id];
    if (const auto found = labels.find(label); found != labels.end())
        return found->second;
    std::int16_t next = 1;
    for (const auto& [_, coord] : labels)
        next = std::max<std::int16_t>(next, static_cast<std::int16_t>(coord + 1));
    if (next <= 0)
        throw std::runtime_error("A latent object states more labels than a coordinate holds");
    labels.emplace(label, next);
    added.push_back({object_id, next, label});
    return next;
}

/**
 * @brief The rows the readings of the latent watch state at a grading.
 *
 * The values and the views carry the instant of their sample, so a sample read again in a later
 * round repeats the key it was written under. The grades and the faults carry the instant of the
 * grading, because every grading grades every check of every object.
 */
[[nodiscard]] inline latent_round latent_round_of(std::span<const latent_reading> readings,
                                                  std::chrono::system_clock::time_point graded_at,
                                                  latent_known& known) {
    latent_round round;
    for (const auto& reading : readings) {
        const auto& sample = reading.sample;
        const auto id = latent_object_id(sample.object);
        if (known.named.insert(id).second)
            round.names.push_back({id, sample.object, sample.kind});
        for (const auto* values : {&sample.values, &sample.law_values})
            for (const auto& value : *values)
                round.values.push_back({id,
                                        latent_coord_of(known, id, value.label, round.coords),
                                        sample.at,
                                        value.value});
        for (const auto& view : sample.views)
            round.views.push_back({id,
                                   view.name,
                                   sample.at,
                                   static_cast<std::int32_t>(view.expected),
                                   static_cast<std::int32_t>(view.delivered),
                                   static_cast<std::int32_t>(view.stale),
                                   view.distance,
                                   view.allowed,
                                   view.profile});
        for (const auto& check : reading.checks) {
            round.grades.push_back(
                {id, check.code, graded_at, static_cast<std::int16_t>(check.grade), check.reason});
            for (const auto& cell : std::set<std::string>(check.where.begin(), check.where.end()))
                round.faults.push_back({id, check.code, graded_at, cell});
        }
    }
    return round;
}

}

#endif
