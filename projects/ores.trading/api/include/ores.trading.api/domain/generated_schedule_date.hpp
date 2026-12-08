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
#ifndef ORES_TRADING_API_DOMAIN_GENERATED_SCHEDULE_DATE_HPP
#define ORES_TRADING_API_DOMAIN_GENERATED_SCHEDULE_DATE_HPP

#include "ores.utility/digest/canonical_form.hpp"
#include "ores.utility/uuid/tenant_id.hpp"
#include <boost/uuid/uuid.hpp>
#include <chrono>
#include <optional>
#include <string>
#include <string_view>

namespace ores::trading::domain {

/**
 * @brief One date of a schedule the schedule engine computed for a leg, keyed to the generated
 * schedule that holds it.
 *
 * One row per date of a generated schedule, owned by the
 * generated_schedule row that holds it.
 *
 * The key of the owning row reaches this table whole, and the ordinal of the
 * date follows it. The dates of one schedule ascend with the ordinal.
 */
struct generated_schedule_date final {
    /**
     * @brief Version number for optimistic locking and change tracking.
     */
    int version = 0;

    /**
     * @brief Tenant identifier for multi-tenancy isolation.
     */
    utility::uuid::tenant_id tenant_id = utility::uuid::tenant_id::system();

    /**
     * @brief The trade whose leg the dates were generated for.
     *
     * The trade row carries the party. The generated rows ride the trade's scope.
     */
    boost::uuids::uuid trade_id;

    /**
     * @brief Which list of the instrument holds the leg: the owner_role of the schedule row the
     * dates were generated from.
     */
    std::string owner_role;

    /**
     * @brief Ordinal of the leg within its list, counting from one.
     */
    int owner_number{};

    /**
     * @brief What the dates are: period_dates, the dates that bound the periods of the leg, or
     * fixing_dates, the dates the leg needs a fixing for.
     *
     * A leg has one generated schedule of each kind. The fixing dates are derived from the period
     * dates, so both kinds name the same source.
     */
    std::string generated_kind;

    /**
     * @brief Ordinal of this date within the generated schedule, counting from one.
     */
    int sequence_number{};

    /**
     * @brief The date.
     */
    std::chrono::year_month_day schedule_date;

    /**
     * @brief For a period date, whether the period that starts at this date is one tenor long.
     * Unset for the last date of a schedule, which starts no period, and for a fixing date.
     */
    std::optional<bool> is_regular;

    /**
     * @brief Username of the person who last modified this generated schedule date.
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
    friend bool operator==(const generated_schedule_date&,
                           const generated_schedule_date&) = default;
};

/**
 * @brief The canonical text of the members of generated_schedule_date the customer agreed to.
 *
 * Renders, in member order, the columns the model declares economic and each
 * group whose own model declares an economic field. The economic digest hashes
 * this text, so a member the customer did not agree to never moves it.
 */
[[nodiscard]] inline std::string canonical_form(const generated_schedule_date&) {
    std::string out = "{";
    out.push_back('}');
    return out;
}

/**
 * @brief Dispatch-key identifier for generated_schedule_date, e.g. for the
 * generic history-diff request and action registries. Single source
 * of truth: every call site spells entity_type_of(value) regardless
 * of which entity it holds.
 */
[[nodiscard]] constexpr std::string_view entity_type_of(const generated_schedule_date&) {
    return "ores.trading.generated_schedule_date";
}

}

#endif
