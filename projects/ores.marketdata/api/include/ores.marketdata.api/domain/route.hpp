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
#ifndef ORES_MARKETDATA_API_DOMAIN_ROUTE_HPP
#define ORES_MARKETDATA_API_DOMAIN_ROUTE_HPP

#include "ores.utility/uuid/tenant_id.hpp"
#include <boost/uuid/uuid.hpp>
#include <chrono>
#include <string>
#include <string_view>

namespace ores::marketdata::domain {

/**
 * @brief The feed a party takes.
 *
 * A route records that one party takes one feed. A party holds one route for each feed it takes,
 * and it may take several feeds of one provider, so a provider that publishes its product across
 * feeds serves a party that routes each of them. A feed switch is one route ended and another
 * opened, and nothing else.
 *
 * The feed must belong to the provider of the route, and the party must hold a subscription to that
 * provider. A change of route is a new version with a reason and a commentary, and the history
 * keeps the earlier routes. The feed must also be ready; the adapter state that says so is held by
 * the task that tracks adapters.
 *
 * The one-value rule is not the route's: a party's series is keyed by the party, the provider and
 * the item, and each observation records the source that produced it, so two feeds of one provider
 * keep one series and one history.
 */
struct route final {
    /**
     * @brief Version number for optimistic locking and change tracking.
     */
    int version = 0;

    /**
     * @brief Tenant identifier for multi-tenancy isolation.
     */
    utility::uuid::tenant_id tenant_id = utility::uuid::tenant_id::system();

    /**
     * @brief Surrogate UUID uniquely identifying this route.
     */
    boost::uuids::uuid id;

    /**
     * @brief The party the route serves. Set server-side from the authenticated session and
     * enforced by row level security.
     */
    boost::uuids::uuid party_id;

    /**
     * @brief References feed.id: the feed the party takes. With the party it is the natural key, so
     * a party has one route for each feed and as many as it needs.
     */
    boost::uuids::uuid feed_id;

    /**
     * @brief References provider.code: the publisher of the feed the route takes. The feed states
     * the provider, and the insert trigger refuses a route whose two disagree, so the column is a
     * copy of a fact the feed already holds and never a key.
     */
    std::string publisher_code;

    /**
     * @brief Username of the person who last modified this route.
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
    friend bool operator==(const route&, const route&) = default;
};

/**
 * @brief Dispatch-key identifier for route, e.g. for the
 * generic history-diff request and action registries. Single source
 * of truth: every call site spells entity_type_of(value) regardless
 * of which entity it holds.
 */
[[nodiscard]] constexpr std::string_view entity_type_of(const route&) {
    return "ores.marketdata.route";
}

}

#endif
