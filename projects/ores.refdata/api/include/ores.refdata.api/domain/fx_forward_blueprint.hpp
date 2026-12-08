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
#ifndef ORES_REFDATA_API_DOMAIN_FX_FORWARD_BLUEPRINT_HPP
#define ORES_REFDATA_API_DOMAIN_FX_FORWARD_BLUEPRINT_HPP

#include "ores.utility/uuid/tenant_id.hpp"
#include <boost/uuid/uuid.hpp>
#include <chrono>
#include <string>
#include <string_view>

namespace ores::refdata::domain {

/**
 * @brief The recipe a party's FX forward set of one currency pair is built by -- the pair and the
 * method.
 *
 * Records that a party holds the FX forward set of one currency pair, and *how* the
 * set is built, as a named, inspectable recipe: the forward set's counterpart of the
 * FX volatility surface blueprint and of the IR curve bootstrap config. See
 * [[id:AB7A0BE5-7EB8-5B44-B98D-05E0CD58E51D][covered interest parity]] for the
 * construction the blueprint records.
 *
 * A currency pair and its convention are reference data every party shares, so the
 * pair alone does not say which forward sets a party wants. The blueprint is that
 * statement. A party's forward sets are the pairs its blueprints name: a pair with no
 * blueprint is not a subject of the party, is never built for it, and is in no report
 * of it. A pair with a blueprint and no set in use is a failure the party is told of.
 *
 * The blueprint names no quote source. The build reads the party's delivered spot of
 * the pair and the party's published funding curve of each currency, and each of
 * those is found by the pair and not by a reference the blueprint holds.
 *
 * method is a small, fixed vocabulary intrinsic to the record, held by a check
 * constraint, as the surface blueprint's smile_model is.
 */
struct fx_forward_blueprint final {
    /**
     * @brief Version number for optimistic locking and change tracking.
     */
    int version = 0;

    /**
     * @brief Tenant identifier for multi-tenancy isolation.
     */
    utility::uuid::tenant_id tenant_id = utility::uuid::tenant_id::system();

    /**
     * @brief Surrogate UUID uniquely identifying this blueprint.
     */
    boost::uuids::uuid id;

    /**
     * @brief Owning party (legal entity) this blueprint belongs to. Set server-side from the
     * authenticated session, enforced by RLS.
     */
    boost::uuids::uuid party_id;

    /**
     * @brief The pair's base currency.
     */
    std::string base_currency_code;

    /**
     * @brief The pair's quote currency.
     */
    std::string quote_currency_code;

    /**
     * @brief The record's display name, as a person writes it, such as EURUSD_CIP. Typed by the
     * caller and never derived. Unique per tenant and per party among the active rows.
     */
    std::string name;

    /**
     * @brief The method the set is built by: covered_interest_parity, the forward rate the spot and
     * the two funding curves imply.
     */
    std::string method;

    /**
     * @brief Username of the person who last modified this FX forward blueprint.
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
    friend bool operator==(const fx_forward_blueprint&, const fx_forward_blueprint&) = default;
};

/**
 * @brief Dispatch-key identifier for fx_forward_blueprint, e.g. for the
 * generic history-diff request and action registries. Single source
 * of truth: every call site spells entity_type_of(value) regardless
 * of which entity it holds.
 */
[[nodiscard]] constexpr std::string_view entity_type_of(const fx_forward_blueprint&) {
    return "ores.refdata.fx_forward_blueprint";
}

}

#endif
