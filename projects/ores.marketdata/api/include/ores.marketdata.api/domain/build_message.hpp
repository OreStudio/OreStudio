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
#ifndef ORES_MARKETDATA_API_DOMAIN_BUILD_MESSAGE_HPP
#define ORES_MARKETDATA_API_DOMAIN_BUILD_MESSAGE_HPP

#include "ores.utility/uuid/tenant_id.hpp"
#include <chrono>
#include <string_view>

namespace ores::marketdata::domain {

/**
 * @brief One message of one attempt to build a produced object.
 *
 * One message of one attempt to build a produced object: a curve, an FX forward
 * ladder, or a volatility surface.
 *
 * An attempt that is refused or deferred writes no set, so the reason was told to
 * the caller and then lost. A reader of the object saw the last set that was
 * published and nothing of the attempts after it. This row keeps the reason with
 * the object. The publication lifecycle writes one row when it refuses to raise a
 * request for a subject, and one when an apply is refused or is deferred. An
 * attempt that publishes writes its set, and the set is its record.
 *
 * It is a record and not a lifecycle: a row is written once and nothing edits it.
 * The messages of the last build of an object are the rows of its party, kind and
 * subject that were written last. A row is written at the instant of the
 * attempt, so the row's own valid_from is that instant.
 */
struct build_message final {
    /**
     * @brief Version number for optimistic locking and change tracking.
     */
    int version = 0;

    /**
     * @brief Tenant identifier for multi-tenancy isolation.
     */
    utility::uuid::tenant_id tenant_id = utility::uuid::tenant_id::system();

    /**
     * @brief Surrogate UUID identifying this message.
     */
    boost::uuids::uuid id;

    /**
     * @brief The party the build was for.
     */
    boost::uuids::uuid party_id;

    /**
     * @brief The kind of produced object: curve, fx_forward, fx_vol_surface or ir_vol_surface. The
     * codes are the ones the read of produced objects uses.
     */
    std::string kind_code = "";

    /**
     * @brief The subject the build was for, in the words the caller named it: the identifier of a
     * bootstrap configuration or of a blueprint, or the code of a pair. It is text because a
     * refusal can come before the subject is resolved.
     */
    std::string subject_key = "";

    /**
     * @brief The market instant the attempt built at.
     */
    std::chrono::system_clock::time_point as_of;

    /**
     * @brief The stable name of the message. It names the step of the lifecycle and what the step
     * did: raise_refused, apply_refused or apply_deferred. A refusal is an error and a deferral is
     * a warning, so the code states the severity too.
     */
    std::string code = "";

    /**
     * @brief The text a person reads. A refusal and a deferral state their reason here.
     */
    std::string message = "";

    /**
     * @brief The data the message is about, as a kind and a key with a colon between them, or
     * nothing when the step that wrote the message does not know it. The kind is curve, with the
     * identifier of the configuration of the curve as the key, fx_spot, with the pair as the key,
     * as in fx_spot:EUR/USD, or funding_curve, with the currency that has no funding curve as the
     * key.
     */
    std::string about = "";

    /**
     * @brief Username of the person who last modified this build message.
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
    friend bool operator==(const build_message&, const build_message&) = default;
};

/**
 * @brief Dispatch-key identifier for build_message, e.g. for the
 * generic history-diff request and action registries. Single source
 * of truth: every call site spells entity_type_of(value) regardless
 * of which entity it holds.
 */
[[nodiscard]] constexpr std::string_view entity_type_of(const build_message&) {
    return "ores.marketdata.build_message";
}

}

#endif
