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
#ifndef ORES_REPORTING_API_DOMAIN_COMPARISON_SIGNOFF_HPP
#define ORES_REPORTING_API_DOMAIN_COMPARISON_SIGNOFF_HPP

#include "ores.utility/uuid/tenant_id.hpp"
#include <boost/uuid/uuid.hpp>
#include <chrono>
#include <string>
#include <string_view>

namespace ores::reporting::domain {

/**
 * @brief The comparison an engine sign-off request names, with the counts of its differences.
 *
 * The detail row of one reporting.engine_comparison_signoff approval request:
 * the diff composite whose comparison a person is asked to sign off, and the
 * counts of its differences when the request was raised. A request is a header.
 * What it is about lives here, keyed by the request's own id, as the body a cut
 * authorisation names lives in ores.reporting.cut_approval_detail.
 *
 * The counts are the sorting of the comparison against the candidate engine's
 * expected changes: how many differences were expected, how many were not, and
 * how many expected changes did not happen. They travel beside the subject
 * because the decider reads them before answering, and the comparison itself is
 * computed when read, so the counts record what the person who asked was shown.
 *
 * request_id is the natural key, so a request signs off one comparison. The row
 * is not a client's to write: the raise writes it with the request.
 */
struct comparison_signoff final {
    /**
     * @brief Version number for optimistic locking and change tracking.
     */
    int version = 0;

    /**
     * @brief Tenant identifier for multi-tenancy isolation.
     */
    utility::uuid::tenant_id tenant_id = utility::uuid::tenant_id::system();

    /**
     * @brief Surrogate UUID identifying this detail row.
     */
    boost::uuids::uuid id;

    /**
     * @brief The approval request this row is the subject of.
     */
    boost::uuids::uuid request_id;

    /**
     * @brief The diff composite run whose comparison the request signs off. The raise checks that
     * the run is a completed diff, so the reference is not a foreign key: a run is a temporal row
     * whose id the store keys with its version.
     */
    boost::uuids::uuid composite_instance_id;

    /**
     * @brief How many differences an expected change of the candidate's engine explains.
     */
    int expected_count = 0;

    /**
     * @brief How many differences no expected change explains.
     */
    int unexpected_count = 0;

    /**
     * @brief How many expected changes the comparison did not find.
     */
    int missing_count = 0;

    /**
     * @brief Username of the person who last modified this comparison signoff.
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
    friend bool operator==(const comparison_signoff&, const comparison_signoff&) = default;
};

/**
 * @brief Dispatch-key identifier for comparison_signoff, e.g. for the
 * generic history-diff request and action registries. Single source
 * of truth: every call site spells entity_type_of(value) regardless
 * of which entity it holds.
 */
[[nodiscard]] constexpr std::string_view entity_type_of(const comparison_signoff&) {
    return "ores.reporting.comparison_signoff";
}

}

#endif
