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
#ifndef ORES_COMPUTE_API_DOMAIN_WORKUNIT_HPP
#define ORES_COMPUTE_API_DOMAIN_WORKUNIT_HPP

#include "ores.utility/uuid/tenant_id.hpp"
#include <boost/uuid/uuid.hpp>
#include <chrono>
#include <string>
#include <string_view>

namespace ores::compute::domain {

/**
 * @brief An abstract job template within a compute batch.
 *
 * Defines the problem to be solved: which app version to use, where the input
 * data lives, and how many times to run it for redundancy. The BOINC equivalent
 * of 'workunit'. Does not track execution state — that belongs to results.
 */
struct workunit final {
    /**
     * @brief Version number for optimistic locking and change tracking.
     */
    int version = 0;

    /**
     * @brief Tenant identifier for multi-tenancy isolation.
     */
    utility::uuid::tenant_id tenant_id = utility::uuid::tenant_id::system();

    /**
     * @brief UUID primary key for the workunit.
     */
    boost::uuids::uuid id;

    /**
     * @brief The party that submitted the batch the workunit belongs to, copied from the session
     * when the batch is created. NULL for work that predates the party scope.
     */
    std::optional<boost::uuids::uuid> party_id;

    /**
     * @brief FK reference to ores_compute_batches_tbl.
     */
    boost::uuids::uuid batch_id;

    /**
     * @brief FK reference to ores_compute_app_versions_tbl.
     */
    boost::uuids::uuid app_version_id;

    /**
     * @brief URI pointing to the zipped input data bundle in object storage.
     */
    std::string input_uri;

    /**
     * @brief URI pointing to the engine config file (ORE XML, Llama JSON, etc.).
     */
    std::string config_uri;

    /**
     * @brief Scheduling priority; higher values are dispatched sooner.
     */
    int priority = 0;

    /**
     * @brief Number of independent results required before this workunit is complete.
     */
    int target_redundancy = 0;

    /**
     * @brief The device the run prices on: cpu, gpu_double or gpu_single. Work in double precision
     * on a GPU goes only to a node whose card has it. NULL when the work states no device.
     */
    std::string device;

    /**
     * @brief FK to the validated canonical result; NULL until the Validator accepts a result.
     */
    boost::uuids::uuid canonical_result_id;

    /**
     * @brief Username of the person who last modified this workunit.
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
     *
     * The transaction-time window's start, which the store sets from its own
     * clock. It travels with the audit members because it is only ever read
     * with them: the history builder takes a version type that carries an
     * actor *and* this timestamp, so an entity without the actor has no use
     * for the timestamp either.
     */
    std::chrono::system_clock::time_point recorded_at;

    /**
     * @brief Value equality.
     *
     * Every generated domain type is a value: two of them are equal when their
     * members are, whatever the entity means. A test that round-trips one
     * through the wire asserts exactly that, so equality is part of the shape
     * rather than something each entity decides -- an entity without it cannot
     * be round-trip tested at all, which is why the omission went unnoticed
     * until the diff payloads were the first generated types to have a test.
     */
    friend bool operator==(const workunit&, const workunit&) = default;
};

/**
 * @brief Dispatch-key identifier for workunit, e.g. for the
 * generic history-diff request and action registries. Single source
 * of truth: every call site spells entity_type_of(value) regardless
 * of which entity it holds.
 */
[[nodiscard]] constexpr std::string_view entity_type_of(const workunit&) {
    return "ores.compute.workunit";
}

}

#endif
