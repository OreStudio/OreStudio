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
#ifndef ORES_MARKETDATA_API_DOMAIN_PARTY_FIXING_WITHDRAWAL_HPP
#define ORES_MARKETDATA_API_DOMAIN_PARTY_FIXING_WITHDRAWAL_HPP

#include "ores.utility/uuid/tenant_id.hpp"
#include <boost/uuid/uuid.hpp>
#include <chrono>
#include <string>
#include <string_view>

namespace ores::marketdata::domain {

/**
 * @brief The withdrawal of an authorised party fixing, in effect while its request is approved.
 *
 * The detail row of one marketdata.party_fixing_withdrawal approval request: the
 * party fixing a party's operations ask to take out of force, the reason and the
 * explanation they give.
 *
 * Nothing is applied, as nothing is applied for the fixing itself. The withdrawal
 * is in effect while its request is approved, and from that instant the read no
 * longer answers the fixing it names. A withdrawal that waits, or was refused or
 * withdrawn, changes nothing. The fixing's row and its request are never written,
 * so both stay readable with who withdrew the fixing, when and why.
 *
 * The withdrawal names the fixing by the request that states it, because that
 * request is the fixing's natural key. request_id is this row's own natural key,
 * so one request withdraws one fixing.
 */
struct party_fixing_withdrawal final {
    /**
     * @brief Version number for optimistic locking and change tracking.
     */
    int version = 0;

    /**
     * @brief Tenant identifier for multi-tenancy isolation.
     */
    utility::uuid::tenant_id tenant_id = utility::uuid::tenant_id::system();

    /**
     * @brief Surrogate UUID identifying this row.
     */
    boost::uuids::uuid id;

    /**
     * @brief The approval request this withdrawal is the subject of.
     */
    boost::uuids::uuid request_id;

    /**
     * @brief The approval request of the party fixing this withdrawal takes out of force.
     */
    boost::uuids::uuid fixing_request_id;

    /**
     * @brief Why the fixing leaves force: a change reason of the fixing category, such as
     * fixing.stated_in_error.
     */
    std::string reason_code;

    /**
     * @brief The explanation, in the person's own words, that the second person reads to decide.
     */
    std::string explanation;

    /**
     * @brief Username of the person who last modified this party fixing withdrawal.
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
    friend bool operator==(const party_fixing_withdrawal&,
                           const party_fixing_withdrawal&) = default;
};

/**
 * @brief Dispatch-key identifier for party_fixing_withdrawal, e.g. for the
 * generic history-diff request and action registries. Single source
 * of truth: every call site spells entity_type_of(value) regardless
 * of which entity it holds.
 */
[[nodiscard]] constexpr std::string_view entity_type_of(const party_fixing_withdrawal&) {
    return "ores.marketdata.party_fixing_withdrawal";
}

}

#endif
