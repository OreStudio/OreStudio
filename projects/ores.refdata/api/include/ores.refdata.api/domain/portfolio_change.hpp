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
#ifndef ORES_REFDATA_API_DOMAIN_PORTFOLIO_CHANGE_HPP
#define ORES_REFDATA_API_DOMAIN_PORTFOLIO_CHANGE_HPP

#include "ores.utility/uuid/tenant_id.hpp"
#include <boost/uuid/uuid.hpp>
#include <chrono>
#include <optional>
#include <string>
#include <string_view>

namespace ores::refdata::domain {

/**
 * @brief One proposed write to a portfolio, held for its request.
 *
 * Do not edit. Change ores.refdata.portfolio and run
 * compass generate.
 */
struct portfolio_change final {
    /**
     * @brief Version number for optimistic locking and change tracking.
     */
    int version = 0;

    /**
     * @brief Tenant identifier for multi-tenancy isolation.
     */
    utility::uuid::tenant_id tenant_id = utility::uuid::tenant_id::system();

    /**
     * @brief UUID identifying this line.
     *
     * One proposed write inside a request.
     */
    boost::uuids::uuid id;

    /**
     * @brief The approval request this line belongs to.
     *
     * References the approval requests table.
     */
    boost::uuids::uuid request_id;

    /**
     * @brief The place of this line in its request, from one.
     */
    int line_no = 0;

    /**
     * @brief What the line proposes: put or delete.
     */
    std::string operation;

    /**
     * @brief The version of the live row the maker read, or zero for a new row.
     */
    int base_version = 0;

    /**
     * @brief Whether the apply has written this line. A line is applied once.
     */
    bool applied = false;

    /**
     * @brief UUID uniquely identifying this portfolio.
     *
     * Surrogate key for the portfolio record.
     */
    boost::uuids::uuid entity_id;

    /**
     * @brief Party that owns this portfolio.
     *
     * Set server-side from the authenticated session. Enforced by RLS.
     */
    boost::uuids::uuid party_id;

    /**
     * @brief Human-readable name for the portfolio.
     *
     * e.g., 'Global Rates', 'APAC Credit'.
     */
    std::string name;

    /**
     * @brief Optional free-text description of the portfolio.
     */
    std::string description;

    /**
     * @brief Self-referencing FK. NULL indicates a root node.
     *
     * Links to the parent portfolio in the hierarchy.
     */
    std::optional<boost::uuids::uuid> parent_portfolio_id;

    /**
     * @brief Business unit responsible for management.
     *
     * References the business_units table.
     */
    std::optional<boost::uuids::uuid> owner_unit_id;

    /**
     * @brief Portfolio purpose classification.
     *
     * References purpose_types lookup (Risk, Regulatory, ClientReporting, Internal). Defaults to
     * Risk so a freshly-constructed portfolio (the Add dialog, before the Purpose Type combo's
     * async populate completes) always carries a value the FK-validation trigger accepts.
     */
    std::string purpose_type = "Risk";

    /**
     * @brief Currency for P&L/risk aggregation at this node.
     *
     * ISO 4217 currency code.
     */
    std::string aggregation_ccy;

    /**
     * @brief If true, node is purely for on-demand reporting.
     *
     * Not persisted in trade attribution when virtual.
     */
    bool is_virtual = false;

    /**
     * @brief The sandbox the portfolio belongs to; absent for an official portfolio.
     *
     * A portfolio belongs to the same sandbox as its parent, or both to none, so no official
     * portfolio contains a sandbox portfolio and no official aggregation can reach one. A sandbox's
     * root portfolios have no parent. Fixed for the portfolio's life.
     */
    std::optional<boost::uuids::uuid> sandbox_id;

    /**
     * @brief Current lifecycle status (Active, Inactive, Closed). No dedicated lookup table exists
     * yet (unlike book_status) -- a fixed three-value list, defaulting to Active for the same
     * reason as purpose_type/book's book_status: a freshly-constructed portfolio always carries a
     * value.
     */
    std::string status = "Active";

    /**
     * @brief Username of the person who last modified this portfolio change.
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
    friend bool operator==(const portfolio_change&, const portfolio_change&) = default;
};

/**
 * @brief Dispatch-key identifier for portfolio_change, e.g. for the
 * generic history-diff request and action registries. Single source
 * of truth: every call site spells entity_type_of(value) regardless
 * of which entity it holds.
 */
[[nodiscard]] constexpr std::string_view entity_type_of(const portfolio_change&) {
    return "ores.refdata.portfolio_change";
}

}

#endif
