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
#ifndef ORES_REFDATA_API_DOMAIN_CROSS_CURRENCY_FIX_FLOAT_CALENDAR_HPP
#define ORES_REFDATA_API_DOMAIN_CROSS_CURRENCY_FIX_FLOAT_CALENDAR_HPP

#include "ores.utility/uuid/tenant_id.hpp"
#include <chrono>
#include <string_view>

namespace ores::refdata::domain {

/**
 * @brief One member calendar of a cross currency fix float convention's SettlementCalendar.
 *
 * One platform calendar of the calendar a cross currency fix float convention states in
 * ORE's <SettlementCalendar>. ORE writes a calendar there as one name or as
 * several joined, and a joint calendar's business days are those of every member.
 * The platform holds each member as a row of its own, so each is checked against
 * ores_refdata_calendars_tbl, as the fixed calendar of a swap convention is
 * held. A convention with one calendar has one row, and a convention that states
 * no settlement calendar has none.
 *
 * The settlement calendar is the only calendar the convention states, so the
 * entity takes the convention's name and not the element's, which keeps the
 * names of its tables within the length PostgreSQL allows.
 *
 * The rows belong to the convention's central row, as the swap terms do, so the
 * part names the convention by its id rather than by its ORE name.
 */
struct cross_currency_fix_float_calendar final {
    /**
     * @brief Version number for optimistic locking and change tracking.
     */
    int version = 0;

    /**
     * @brief Tenant identifier for multi-tenancy isolation.
     */
    utility::uuid::tenant_id tenant_id = utility::uuid::tenant_id::system();

    /**
     * @brief The surrogate key of this member row.
     */
    boost::uuids::uuid id;

    /**
     * @brief The central convention row this member belongs to. A joint calendar has one row for
     * each member, so a convention may have several.
     */
    boost::uuids::uuid convention_id;

    /**
     * @brief The party that owns the convention this member belongs to. Carried so row level
     * security can isolate the member without a join.
     */
    boost::uuids::uuid party_id;

    /**
     * @brief The platform code of the member calendar, such as TARGET or UnitedKingdom.Settlement.
     */
    std::string calendar_code;

    /**
     * @brief Username of the person who last modified this cross currency fix float calendar.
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
    friend bool operator==(const cross_currency_fix_float_calendar&,
                           const cross_currency_fix_float_calendar&) = default;
};

/**
 * @brief Dispatch-key identifier for cross_currency_fix_float_calendar, e.g. for the
 * generic history-diff request and action registries. Single source
 * of truth: every call site spells entity_type_of(value) regardless
 * of which entity it holds.
 */
[[nodiscard]] constexpr std::string_view entity_type_of(const cross_currency_fix_float_calendar&) {
    return "ores.refdata.cross_currency_fix_float_calendar";
}

}

#endif
