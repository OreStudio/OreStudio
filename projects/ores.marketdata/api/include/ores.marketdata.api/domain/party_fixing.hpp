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
#ifndef ORES_MARKETDATA_API_DOMAIN_PARTY_FIXING_HPP
#define ORES_MARKETDATA_API_DOMAIN_PARTY_FIXING_HPP

#include "ores.utility/uuid/tenant_id.hpp"
#include <boost/uuid/uuid.hpp>
#include <chrono>
#include <string>
#include <string_view>

namespace ores::marketdata::domain {

/**
 * @brief The fixing a party states for a day, in force while its request is approved.
 *
 * The detail row of one marketdata.party_fixing approval request: the value a
 * party states for one fixing on one day, the reason it states it and the
 * explanation it gives.
 *
 * The row is the party's own act and never the platform's observation. What a
 * publisher stated stays in market_fixing, which this entity does not write. The
 * subject is the party, the fixing's oresmd address and the day. The address is
 * kept as the trade's leg states it, so a day no series holds can still be stated,
 * and the series that answers the address is resolved when the fixing is read.
 *
 * Nothing is applied. The row is in force while its request is approved: a
 * request that waits, or was withdrawn or refused, fixes nothing, and reversing an
 * approval takes the row out of force in the same act. request_id is the natural
 * key, so a request authorises one fixing. A later request for the same party,
 * address and day overrides an earlier one, and the read answers the one approved
 * last.
 */
struct party_fixing final {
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
     * @brief The approval request this fixing is the subject of.
     */
    boost::uuids::uuid request_id;

    /**
     * @brief The party that states the fixing. Two parties that state the same fixing on the same
     * day state two rows, and neither reads the other's.
     */
    boost::uuids::uuid party_id;

    /**
     * @brief The fixing the value is for, as its oresmd address, such as
     * =oresmd://ir/USD?type=fixing&index=overnight&name=SOFR=. It is the address a floating leg
     * names, stored as the leg stores it.
     */
    std::string oresmd_uri;

    /**
     * @brief The day the value fixes.
     */
    std::chrono::year_month_day fixing_date;

    /**
     * @brief The value the party states, as a decimal string, in the form market_fixing holds a
     * publisher's value.
     */
    std::string value;

    /**
     * @brief Why the party states the value: a change reason of the fixing category, such as
     * fixing.not_published. It is the reason for the fixing, where change_reason_code is the reason
     * this row was written.
     */
    std::string reason_code;

    /**
     * @brief The party's explanation, in its own words: where the value came from and why the
     * platform's value is absent or not used.
     */
    std::string explanation;

    /**
     * @brief Username of the person who last modified this party fixing.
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
    friend bool operator==(const party_fixing&, const party_fixing&) = default;
};

/**
 * @brief Dispatch-key identifier for party_fixing, e.g. for the
 * generic history-diff request and action registries. Single source
 * of truth: every call site spells entity_type_of(value) regardless
 * of which entity it holds.
 */
[[nodiscard]] constexpr std::string_view entity_type_of(const party_fixing&) {
    return "ores.marketdata.party_fixing";
}

}

#endif
