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
#ifndef ORES_REFDATA_API_DOMAIN_VALUATION_ROUTE_HPP
#define ORES_REFDATA_API_DOMAIN_VALUATION_ROUTE_HPP

#include "ores.utility/uuid/tenant_id.hpp"
#include <chrono>
#include <string>
#include <string_view>

namespace ores::refdata::domain {

/**
 * @brief How a book's trades are valued: by the engine, from an external mark, or not at all.
 *
 * Reference data table defining how a book's trades are valued --
 * independent of its risk role (see book_purpose_type) and of how its
 * ledger is fed (see ledger_feed_type). Values: 'Grid' (a report run sends
 * the book's trades to the engine), 'Manual' (the book carries real risk, but
 * its value is an external mark, so a report run does not send it to the
 * engine and does not count a missing market address as a gap), and 'None'
 * (the book is not valued).
 *
 * The route is not a book purpose. A purpose such as 'Test' says the book
 * never carries real risk, while a manually valued trade carries real risk
 * and only its value comes from outside the engine. A book has exactly one
 * route at a time, and the system tenant manages the set. See
 * [[id:74AA46EB-64ED-4FD7-B212-AEC164648B84][Book classification]] for why a book attribute of this
 * kind is a lookup entity rather than booleans.
 */
struct valuation_route final {
    /**
     * @brief Version number for optimistic locking and change tracking.
     */
    int version = 0;

    /**
     * @brief Tenant identifier for multi-tenancy isolation.
     */
    utility::uuid::tenant_id tenant_id = utility::uuid::tenant_id::system();

    /**
     * @brief Unique valuation route code.
     *
     * Examples: 'Grid', 'Manual', 'None'.
     */
    std::string code;

    /**
     * @brief Human-readable name for the valuation route.
     */
    std::string name;

    /**
     * @brief Detailed description of the valuation route and how a report run treats a book that
     * has it.
     */
    std::string description;

    /**
     * @brief Order for UI display purposes.
     */
    int display_order = 0;

    /**
     * @brief Username of the person who last modified this valuation route.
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
    friend bool operator==(const valuation_route&, const valuation_route&) = default;
};

/**
 * @brief Dispatch-key identifier for valuation_route, e.g. for the
 * generic history-diff request and action registries. Single source
 * of truth: every call site spells entity_type_of(value) regardless
 * of which entity it holds.
 */
[[nodiscard]] constexpr std::string_view entity_type_of(const valuation_route&) {
    return "ores.refdata.valuation_route";
}

}

#endif
