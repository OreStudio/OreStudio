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
#ifndef ORES_MARKETDATA_API_DOMAIN_PUBLICATION_HPP
#define ORES_MARKETDATA_API_DOMAIN_PUBLICATION_HPP

#include "ores.utility/uuid/tenant_id.hpp"
#include <chrono>
#include <string_view>

namespace ores::marketdata::domain {

/**
 * @brief One act of publishing, and the sets that belong to it.
 *
 * One act of publishing, as the act and not as the items it moved.
 *
 * A scheduled republication moves every curve a party has inside one clock minute,
 * and it does so through one call that holds the party, the account, one as-of and
 * the list of curves it publishes. None of that was recorded: each set stamped its
 * own published_at when its own apply committed, so the sets of one act could be
 * told apart only by reading the clock, and two acts in one minute could not be
 * told apart at all.
 *
 * This row states the act once. Every publish row of every kind names the
 * publication it belongs to, so the items of one act are a join rather than an
 * inference, a notice about the act is one notice, and the screen that lists what an
 * act published is a read of the sets that name it.
 *
 * It is a record and not a lifecycle: a row is written when the act first moves a
 * set and nothing edits it afterwards. The publisher and the instant are stamped on
 * the row rather than on each set, and a set keeps its own copy of both so that a
 * reader of a set alone still reads when and by whom it was published.
 */
struct publication final {
    /**
     * @brief Version number for optimistic locking and change tracking.
     */
    int version = 0;

    /**
     * @brief Tenant identifier for multi-tenancy isolation.
     */
    utility::uuid::tenant_id tenant_id = utility::uuid::tenant_id::system();

    /**
     * @brief Surrogate UUID identifying this act of publishing.
     */
    boost::uuids::uuid id;

    /**
     * @brief The party whose sets the act moved.
     *
     * A sweep publishes the curves of one party at a time because the publish names the
     * configuration and the party it belongs to, so the party is a fact of the act and not of each
     * set.
     */
    boost::uuids::uuid party_id;

    /**
     * @brief The username of the account that ran the act.
     *
     * The account is the publisher and not the decider: a person's publish names the person who
     * applied it, and a scheduled sweep names the account the scheduler acts as.
     */
    std::string published_by = "";

    /**
     * @brief The instant the act published, to the second.
     *
     * It is stamped once for the act, by the first apply that moves a set, so every set of one act
     * carries the same instant in its own row.
     */
    std::chrono::system_clock::time_point published_at;

    /**
     * @brief The market instant the act built its sets at.
     *
     * A sweep reads the market once and builds every curve at that one as-of, so the as-of belongs
     * to the act and not to the item.
     */
    std::chrono::system_clock::time_point as_of;

    /**
     * @brief What caused the act: scheduled for a firing of the sweep, manual for a person
     * publishing a set through an approved request.
     *
     * A reader that wants to know why a set moved reads the cause here rather than inferring it
     * from the hour.
     */
    std::string origin_code = "";

    /**
     * @brief Username of the person who last modified this publication.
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
    friend bool operator==(const publication&, const publication&) = default;
};

/**
 * @brief Dispatch-key identifier for publication, e.g. for the
 * generic history-diff request and action registries. Single source
 * of truth: every call site spells entity_type_of(value) regardless
 * of which entity it holds.
 */
[[nodiscard]] constexpr std::string_view entity_type_of(const publication&) {
    return "ores.marketdata.publication";
}

}

#endif
