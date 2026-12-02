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
/**
 * AUTO-GENERATED FILE - DO NOT EDIT MANUALLY
 * Template: cpp_domain_type_class.hpp.mustache
 * To modify, update the template and regenerate.
 */
#ifndef ORES_DQ_DOMAIN_DATASET_LICENCE_HPP
#define ORES_DQ_DOMAIN_DATASET_LICENCE_HPP

#include <chrono>
#include <string_view>

namespace ores::dq::domain {

/**
 * @brief Links a dataset to a licence its values come under.
 *
 * Junction table linking a dataset to the licences of the values it carries.
 * Both sides are codes for loose coupling, as the bundle members are: a dataset
 * may name a licence before any subsystem has imported the values, and a licence
 * may be named by a dataset no environment has installed.
 *
 * A dataset with no row here is under no licence, which is the case for the
 * platform's own vocabulary. A dataset whose values come from a publisher holds
 * one row per publisher whose terms apply.
 */
struct dataset_licence final {
    /**
     * @brief Version number for optimistic locking and change tracking.
     */
    int version = 0;

    /**
     * @brief Tenant identifier for multi-tenancy isolation.
     */
    std::string tenant_id;

    /**
     * @brief Code of the licence this membership names.
     *
     * References licence.code (soft FK).
     */
    std::string licence_code;

    /**
     * @brief Code of the dataset whose values come under the licence.
     *
     * References dataset.code (soft FK).
     */
    std::string dataset_code;

    /**
     * @brief Order in which the licences of one dataset are listed.
     *
     * Lower numbers appear first, so the order a dataset names its licences is stable and a screen
     * lists them as the seed wrote them.
     */
    int display_order = 0;

    /**
     * @brief Username of the person who last modified this dataset licence.
     */
    std::string modified_by;

    /**
     * @brief Username of the account that performed this action.
     */
    std::string performed_by;

    /**
     * @brief Code identifying the reason for the change.
     *
     * References change_reasons table (soft FK).
     */
    std::string change_reason_code;

    /**
     * @brief Free-text commentary explaining the change.
     */
    std::string change_commentary;

    /**
     * @brief Timestamp when this version of the record was recorded.
     */
    std::chrono::system_clock::time_point recorded_at;

    /**
     * @brief Value equality, on the same terms as an entity's.
     */
    friend bool operator==(const dataset_licence&, const dataset_licence&) = default;
};

/**
 * @brief Dispatch-key identifier for dataset_licence, e.g. for the
 * generic history-diff request and action registries. Single source
 * of truth: every call site spells entity_type_of(value) regardless
 * of which entity it holds.
 */
[[nodiscard]] constexpr std::string_view entity_type_of(const dataset_licence&) {
    return "ores.dq.dataset_licence";
}

}

#endif
