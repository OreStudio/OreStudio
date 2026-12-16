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
#ifndef ORES_REPORTING_API_DOMAIN_COMPOSITE_AWAIT_HPP
#define ORES_REPORTING_API_DOMAIN_COMPOSITE_AWAIT_HPP

#include "ores.utility/uuid/tenant_id.hpp"
#include <chrono>
#include <string_view>

namespace ores::reporting::domain {

/**
 * @brief The note that a composite run's await step waits for its children.
 *
 * When a composite run reaches its await step, the service records one row here
 * that names the step and the step's workflow instance, and completes nothing.
 * The step completes when the last child of the composite reaches a terminal
 * state: that child's own transition checks the row, and the sweep the step runs
 * when it starts checks it once more, so a child that finished before the row
 * was written is not missed. The row is deleted once the step is answered.
 *
 * The table is temporal like any tenant table, so its key begins with the
 * tenant and answering a step closes the row rather than erasing it; the closed
 * rows record which composite waited on which step, and when.
 *
 * Every read and write acts inside the tenant that owns the row. The sweep at
 * service start lists the tenants and reads each one's rows under that tenant,
 * so no session ever reads another tenant's rows.
 */
struct composite_await final {
    /**
     * @brief Version number for optimistic locking and change tracking.
     */
    int version = 0;

    /**
     * @brief Tenant identifier for multi-tenancy isolation.
     */
    utility::uuid::tenant_id tenant_id = utility::uuid::tenant_id::system();

    /**
     * @brief The composite run whose await step is outstanding. A run has one await step, so this
     * column is the whole key.
     */
    boost::uuids::uuid composite_instance_id;

    /**
     * @brief The await step to complete when the last child is terminal.
     */
    std::string workflow_step_id;

    /**
     * @brief The workflow instance the step belongs to.
     */
    std::string workflow_instance_id;

    /**
     * @brief When the link was recorded.
     */
    std::chrono::system_clock::time_point created_at;

    /**
     * @brief Username of the person who last modified this await.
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
    friend bool operator==(const composite_await&, const composite_await&) = default;
};

/**
 * @brief Dispatch-key identifier for composite_await, e.g. for the
 * generic history-diff request and action registries. Single source
 * of truth: every call site spells entity_type_of(value) regardless
 * of which entity it holds.
 */
[[nodiscard]] constexpr std::string_view entity_type_of(const composite_await&) {
    return "ores.reporting.composite_await";
}

}

#endif
