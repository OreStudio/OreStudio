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
#ifndef ORES_TRADING_API_DOMAIN_GENERATED_SCHEDULE_HPP
#define ORES_TRADING_API_DOMAIN_GENERATED_SCHEDULE_HPP

#include "ores.utility/digest/canonical_form.hpp"
#include "ores.utility/uuid/tenant_id.hpp"
#include <boost/uuid/uuid.hpp>
#include <chrono>
#include <optional>
#include <string>
#include <string_view>

namespace ores::trading::domain {

/**
 * @brief One schedule the schedule engine computed for a leg, with the stated schedule it came
 * from, the calendar horizon it was computed over, when, and whether it is stale.
 *
 * One row per schedule the engine computed for a leg of a trade.
 *
 * A trade states a schedule as rules or as a list of dates, and
 * instrument_schedule holds what it states. A rule states no date: a
 * calendar expands it. This table and its child, generated_schedule_date,
 * hold what the expansion gave, so the dates a leg pays and fixes on can be
 * read and joined without the engine.
 *
 * The rows are computed and not stated. They are kept apart from the stated
 * schedule so that a reader of a trade's economics, such as an export of the
 * document, never meets a date the document did not state.
 *
 * Each row carries its provenance: the stated schedule it was generated from,
 * the first and the last day of the calendar horizon the engine read, and the
 * time of the computation. A change to the stated schedule or to a calendar
 * marks the row stale. A stale row still holds the dates of the earlier
 * computation; a later run of the engine replaces them.
 */
struct generated_schedule final {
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
     * @brief The schedule_role of the stated schedule the dates were generated from.
     */
    std::string source_schedule_role;

    /**
     * @brief The sequence_number of the stated schedule the dates were generated from.
     */
    int source_sequence_number = 0;

    /**
     * @brief First day of the calendar horizon the engine read.
     *
     * The engine answers only inside the horizon of the materialised calendar days. A schedule that
     * passes it is refused and writes no row.
     */
    std::chrono::year_month_day horizon_first;

    /**
     * @brief Last day of the calendar horizon the engine read.
     */
    std::chrono::year_month_day horizon_last;

    /**
     * @brief The codes of the calendars the engine read, joined by commas, in order and each once.
     * A name of ORE in the stated schedule gives the codes it stands for. The fixing dates of a leg
     * also hold the codes of its period dates, because they are derived from them. Empty when the
     * dates were read from no calendar.
     *
     * A change to a materialised day of one of these calendars, inside the horizon, marks the
     * schedule stale. Refdata announces the change, and the trading service marks the rows.
     */
    std::string calendar_codes;

    /**
     * @brief When the engine computed the dates: the time the run began to read the calendars, so a
     * calendar whose days changed after it may have been read before the change.
     */
    std::chrono::system_clock::time_point computed_at;

    /**
     * @brief True when the stated schedule or a calendar changed after the dates were computed, so
     * the dates may no longer be the ones the rules give.
     */
    bool is_stale = false;

    /**
     * @brief Username of the person who last modified this generated schedule.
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
    friend bool operator==(const generated_schedule&, const generated_schedule&) = default;
};

/**
 * @brief The canonical text of the members of generated_schedule the customer agreed to.
 *
 * Renders, in member order, the columns the model declares economic and each
 * group whose own model declares an economic field. The economic digest hashes
 * this text, so a member the customer did not agree to never moves it.
 */
[[nodiscard]] inline std::string canonical_form(const generated_schedule&) {
    std::string out = "{";
    out.push_back('}');
    return out;
}

/**
 * @brief Dispatch-key identifier for generated_schedule, e.g. for the
 * generic history-diff request and action registries. Single source
 * of truth: every call site spells entity_type_of(value) regardless
 * of which entity it holds.
 */
[[nodiscard]] constexpr std::string_view entity_type_of(const generated_schedule&) {
    return "ores.trading.generated_schedule";
}

}

#endif
