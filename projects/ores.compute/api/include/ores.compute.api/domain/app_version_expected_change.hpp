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
#ifndef ORES_COMPUTE_API_DOMAIN_APP_VERSION_EXPECTED_CHANGE_HPP
#define ORES_COMPUTE_API_DOMAIN_APP_VERSION_EXPECTED_CHANGE_HPP

#include "ores.utility/uuid/tenant_id.hpp"
#include <boost/uuid/uuid.hpp>
#include <chrono>
#include <optional>
#include <string>
#include <string_view>

namespace ores::compute::domain {

/**
 * @brief A change an app version is expected to make to the figures of a run, against the version
 * before it.
 *
 * A change an app version states it makes to the figures a run computes, against
 * the version before it. A release note says what moved; this row says it in the
 * terms a comparison of two runs reads, so the comparison can sort each
 * difference it finds into expected, unexpected, or expected but missing.
 *
 * A row selects the figures it is about by family, measure and trade type; a
 * selector left empty matches any value. It states the kind of difference it
 * expects: new, a figure only the candidate computes; removed, a figure only
 * the baseline computes; or moved, a figure both compute that changed, by any
 * amount above the tolerance the comparison is read at. A column an engine adds to a report is a
 * new measure of that report's family.
 */
struct app_version_expected_change final {
    /**
     * @brief Version number for optimistic locking and change tracking.
     */
    int version = 0;

    /**
     * @brief Tenant identifier for multi-tenancy isolation.
     */
    utility::uuid::tenant_id tenant_id = utility::uuid::tenant_id::system();

    /**
     * @brief UUID primary key for the expected change.
     */
    boost::uuids::uuid id;

    /**
     * @brief The app version that makes the change.
     */
    boost::uuids::uuid app_version_id;

    /**
     * @brief The output family the change is in, such as npv_report or xva_report; empty for any
     * family.
     */
    std::optional<std::string> family;

    /**
     * @brief The measure, or the report column, the change is in, such as AllocatedFBA; empty for
     * any measure.
     */
    std::optional<std::string> measure;

    /**
     * @brief The trade type the change is about, as the engine names it, such as Swaption; empty
     * for any trade.
     */
    std::optional<std::string> trade_type;

    /**
     * @brief The kind of difference expected: new, removed or moved.
     */
    std::string change_kind;

    /**
     * @brief For a moved change, the largest absolute change that is still the expected one; empty
     * for a change of any size. A move beyond it is a different change from the one the release
     * states, so the comparison sorts it as unexpected.
     */
    std::optional<double> tolerance;

    /**
     * @brief What changes and why, in the words of the release.
     */
    std::string description;

    /**
     * @brief Username of the person who last modified this expected change.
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
    friend bool operator==(const app_version_expected_change&,
                           const app_version_expected_change&) = default;
};

/**
 * @brief Dispatch-key identifier for app_version_expected_change, e.g. for the
 * generic history-diff request and action registries. Single source
 * of truth: every call site spells entity_type_of(value) regardless
 * of which entity it holds.
 */
[[nodiscard]] constexpr std::string_view entity_type_of(const app_version_expected_change&) {
    return "ores.compute.app_version_expected_change";
}

}

#endif
