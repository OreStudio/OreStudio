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
#ifndef ORES_REPORTING_API_DOMAIN_REPORT_TYPE_HPP
#define ORES_REPORTING_API_DOMAIN_REPORT_TYPE_HPP

#include "ores.utility/uuid/tenant_id.hpp"
#include <chrono>
#include <string>
#include <string_view>

namespace ores::reporting::domain {

/**
 * @brief Supported report category classifications.
 *
 * Reference data table defining valid report type classifications.
 * Example: 'risk'.
 *
 * Report types are managed by the system tenant. A report type names the
 * workflow its reports run and, through the report type configuration type
 * junction, the configuration types a run requires.
 */
struct report_type final {
    /**
     * @brief Version number for optimistic locking and change tracking.
     */
    int version = 0;

    /**
     * @brief Tenant identifier for multi-tenancy isolation.
     */
    utility::uuid::tenant_id tenant_id = utility::uuid::tenant_id::system();

    /**
     * @brief Unique report type code.
     *
     * Example: 'risk'.
     */
    std::string code;

    /**
     * @brief Human-readable name for the report type.
     */
    std::string name;

    /**
     * @brief Detailed description of the report type.
     */
    std::string description;

    /**
     * @brief Order for UI display purposes.
     */
    int display_order = 0;

    /**
     * @brief The registered workflow a report of this type runs.
     *
     * The type name a workflow definition registers under, so starting a report selects its
     * workflow from its type rather than from code. Example: 'report_execution_workflow'.
     */
    std::string workflow_type;

    /**
     * @brief What a run of this type writes: 'metrics', rows in the result stores under its own
     * instance, so the run reads as a report; or 'comparison', the differences between two runs. A
     * definition whose type's output is a comparison cannot be a member of a composite.
     */
    std::string output_kind;

    /**
     * @brief The roles a composite of this type combines, comma-separated, such as
     * 'baseline,candidate' for a diff. Empty for a type that is not a group type, whose definitions
     * have no members.
     *
     * How many members fill each role is the group type's own rule, checked when its combination
     * runs: a diff needs one baseline and one candidate, a partition two or more parts.
     */
    std::string member_roles;

    /**
     * @brief Username of the person who last modified this report type.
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
    friend bool operator==(const report_type&, const report_type&) = default;
};

/**
 * @brief Dispatch-key identifier for report_type, e.g. for the
 * generic history-diff request and action registries. Single source
 * of truth: every call site spells entity_type_of(value) regardless
 * of which entity it holds.
 */
[[nodiscard]] constexpr std::string_view entity_type_of(const report_type&) {
    return "ores.reporting.report_type";
}

}

#endif
