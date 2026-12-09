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
#ifndef ORES_MARKETDATA_API_DOMAIN_IR_CURVE_CANDIDATE_HPP
#define ORES_MARKETDATA_API_DOMAIN_IR_CURVE_CANDIDATE_HPP

#include "ores.utility/uuid/tenant_id.hpp"
#include <boost/uuid/uuid.hpp>
#include <chrono>
#include <string>
#include <string_view>

namespace ores::marketdata::domain {

/**
 * @brief The candidate of one interest rate curve bootstrap and its checks.
 *
 * A bootstrap solves a curve configuration's pillars against the quotes they read
 * at an as-of, and writes the discount factors as observations of the
 * configuration's output series. Those observations are the candidate's points.
 * This record is what the bootstrap found beside them: whether it converged, the
 * configuration version it followed and the facts the curve's health is graded
 * from. The series each point read are on the point's observation_lineage, and
 * the output series is the one the configuration version names. A publish names a version of this
 * record, so a decision covers the numbers it was raised for.
 *
 * The configuration and the as-of are the natural key, and the id is derived from
 * both, so a bootstrap of the same configuration at the same as-of names the same
 * record. A bootstrap whose result is unchanged writes nothing; one whose result
 * changed writes a new version, and its history keeps the earlier one.
 *
 * A bootstrap that did not converge is a candidate too, with no points and the
 * reason it failed, so the raise can refuse it in words a person reads. A
 * bootstrap whose inputs have not arrived is not: it waits, and writes nothing.
 */
struct ir_curve_candidate final {
    /**
     * @brief Version number for optimistic locking and change tracking.
     */
    int version = 0;

    /**
     * @brief Tenant identifier for multi-tenancy isolation.
     */
    utility::uuid::tenant_id tenant_id = utility::uuid::tenant_id::system();

    /**
     * @brief Surrogate UUID identifying this record, derived from the configuration and the as-of
     * so a rerun names the same record.
     */
    boost::uuids::uuid id;

    /**
     * @brief The ir_curve_bootstrap_config (in ores.refdata) the bootstrap followed.
     */
    boost::uuids::uuid bootstrap_config_id;

    /**
     * @brief The instant the bootstrap read its quotes at, and the instant its points are dated.
     */
    std::chrono::system_clock::time_point as_of;

    /**
     * @brief The party that owns the configuration, and so the curve.
     */
    boost::uuids::uuid party_id;

    /**
     * @brief The version of the configuration the bootstrap followed.
     */
    int bootstrap_config_version = 0;

    /**
     * @brief Why the bootstrap did not converge, in the words a person reads. Empty when it
     * converged, which is how a converged candidate is told from one that is not.
     */
    std::string failure_reason;

    /**
     * @brief Serialised JSON array of the facts the curve's health is graded from, one per pillar
     * and so one per point written, in the shape the publish record holds. Empty when the bootstrap
     * did not converge.
     */
    std::string health_pillars;

    /**
     * @brief Username of the person who last modified this interest rate curve candidate.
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
    friend bool operator==(const ir_curve_candidate&, const ir_curve_candidate&) = default;
};

/**
 * @brief Dispatch-key identifier for ir_curve_candidate, e.g. for the
 * generic history-diff request and action registries. Single source
 * of truth: every call site spells entity_type_of(value) regardless
 * of which entity it holds.
 */
[[nodiscard]] constexpr std::string_view entity_type_of(const ir_curve_candidate&) {
    return "ores.marketdata.ir_curve_candidate";
}

}

#endif
