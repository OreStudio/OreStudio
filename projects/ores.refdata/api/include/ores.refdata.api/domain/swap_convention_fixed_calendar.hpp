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
#ifndef ORES_REFDATA_API_DOMAIN_SWAP_CONVENTION_FIXED_CALENDAR_HPP
#define ORES_REFDATA_API_DOMAIN_SWAP_CONVENTION_FIXED_CALENDAR_HPP

#include "ores.utility/uuid/tenant_id.hpp"
#include <chrono>
#include <string>
#include <string_view>

namespace ores::refdata::domain {

/**
 * @brief One member calendar of a swap convention's FixedCalendar.
 *
 * One platform calendar of the calendar a swap convention states in ORE's
 * <FixedCalendar>. ORE writes a calendar there as one name or as several joined, and
 * a joint calendar's business days are those of every member. The platform holds
 * each member as a row of its own, so each is checked against
 * ores_refdata_calendars_tbl, as the advance calendars of a currency pair
 * convention are held. A convention with one calendar has one row.
 *
 * The rows of a convention are written whole: the conventions document states
 * every member, and the platform translates each to and from ORE's names at the
 * ORE boundary. A member a later document no longer states is not removed by
 * that document's import, as no family's import removes a row the document does
 * not name.
 */
struct swap_convention_fixed_calendar final {
    /**
     * @brief Version number for optimistic locking and change tracking.
     */
    int version = 0;

    /**
     * @brief Tenant identifier for multi-tenancy isolation.
     */
    utility::uuid::tenant_id tenant_id = utility::uuid::tenant_id::system();

    /**
     * @brief The member's key: the convention's id and the calendar code joined by a vertical bar,
     * so a convention holds a calendar once and an import that states the same member replaces its
     * row.
     */
    std::string id;

    /**
     * @brief The party that owns the convention. Set from the session that writes the document, and
     * enforced by row level security.
     */
    boost::uuids::uuid party_id;

    /**
     * @brief The id of the swap convention this calendar belongs to, as
     * ores_refdata_swap_conventions_tbl.id holds it.
     */
    std::string convention_id;

    /**
     * @brief The platform code of the member calendar, such as TARGET or UnitedKingdom.Settlement.
     */
    std::string calendar_code;

    /**
     * @brief Username of the person who last modified this swap convention fixed calendar.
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
    friend bool operator==(const swap_convention_fixed_calendar&,
                           const swap_convention_fixed_calendar&) = default;
};

/**
 * @brief Dispatch-key identifier for swap_convention_fixed_calendar, e.g. for the
 * generic history-diff request and action registries. Single source
 * of truth: every call site spells entity_type_of(value) regardless
 * of which entity it holds.
 */
[[nodiscard]] constexpr std::string_view entity_type_of(const swap_convention_fixed_calendar&) {
    return "ores.refdata.swap_convention_fixed_calendar";
}

}

#endif
