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
#ifndef ORES_REFDATA_API_DOMAIN_SWAP_CONVENTION_HPP
#define ORES_REFDATA_API_DOMAIN_SWAP_CONVENTION_HPP

#include "ores.utility/uuid/tenant_id.hpp"
#include <chrono>
#include <optional>
#include <string>
#include <string_view>

namespace ores::refdata::domain {

/**
 * @brief Conventions for a vanilla interest rate swap.
 *
 * Defines the fixed-leg schedule and the floating-leg index for a standard
 * interest rate swap. Used by ORE to bootstrap par swap rates off a yield
 * curve. Corresponds to the <Swap> element in ORE conventions.xml. Its fixed
 * calendar, which may join several calendars, is held as one row per member in
 * [[id:598FA282-F0C0-4C80-99BC-74C59217BEDD][ores.refdata.swap_convention_fixed_calendar]].
 */
struct swap_convention final {
    /**
     * @brief Version number for optimistic locking and change tracking.
     */
    int version = 0;

    /**
     * @brief Tenant identifier for multi-tenancy isolation.
     */
    utility::uuid::tenant_id tenant_id = utility::uuid::tenant_id::system();

    /**
     * @brief Unique convention identifier.
     *
     * Examples: 'EUR-6M-SWAP-CONVENTIONS', 'USD-3M-SWAP-CONVENTIONS'.
     */
    std::string id;

    /**
     * @brief The party that owns the document this row belongs to. Set from the session that writes
     * the document, and enforced by row level security, so a party sees only its own configuration.
     */
    boost::uuids::uuid party_id;

    /**
     * @brief Fixed-leg payment frequency (canonical CDM, e.g. 'Annual').
     */
    std::string fixed_frequency;

    /**
     * @brief Business day convention for the fixed leg (canonical FpML).
     */
    std::optional<std::string> fixed_convention;

    /**
     * @brief Day count fraction for the fixed leg (canonical FpML, e.g. '30/360').
     */
    std::string fixed_day_count_fraction;

    /**
     * @brief Floating-leg index identifier (e.g. 'EUR-EURIBOR-6M').
     */
    std::string index;

    /**
     * @brief Floating-leg payment frequency override (canonical CDM). When absent the frequency is
     * derived from the index tenor.
     */
    std::optional<std::string> float_frequency;

    /**
     * @brief Sub-period coupon type when the float leg uses sub-periods. Either 'Compounding' or
     * 'Averaging'.
     */
    std::optional<std::string> sub_periods_coupon_type;

    /**
     * @brief The oresmd URI of the market data this convention needs: the index of the floating
     * leg, for example 'oresmd://ir/EUR?type=fixing&index=ibor&name=EURIBOR&tenor=6M' for
     * 'EUR-EURIBOR-6M'. Classification: identifier — the address pins the one index the floating
     * leg uses.
     *
     * The column holds the address as a value, so refdata depends on the oresmd format as a
     * contract only and never on the marketdata library or its tables. Nullable, because no
     * convention is required to state its address yet.
     */
    std::optional<std::string> oresmd_uri;

    /**
     * @brief Username of the person who last modified this swap convention.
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
    friend bool operator==(const swap_convention&, const swap_convention&) = default;
};

/**
 * @brief Dispatch-key identifier for swap_convention, e.g. for the
 * generic history-diff request and action registries. Single source
 * of truth: every call site spells entity_type_of(value) regardless
 * of which entity it holds.
 */
[[nodiscard]] constexpr std::string_view entity_type_of(const swap_convention&) {
    return "ores.refdata.swap_convention";
}

}

#endif
