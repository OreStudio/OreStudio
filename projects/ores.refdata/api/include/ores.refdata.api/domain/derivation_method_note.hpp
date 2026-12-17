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
#ifndef ORES_REFDATA_API_DOMAIN_DERIVATION_METHOD_NOTE_HPP
#define ORES_REFDATA_API_DOMAIN_DERIVATION_METHOD_NOTE_HPP

#include "ores.utility/uuid/tenant_id.hpp"
#include <chrono>
#include <string>
#include <string_view>

namespace ores::refdata::domain {

/**
 * @brief How a derivation method made a value, and what the value cannot be trusted for.
 *
 * The human half of the stamp a derived market_series carries. A series states
 * its derivation_kind and derivation_config_version; the note for that pair
 * states, in a few sentences, the assumptions the method rests on, what it fits,
 * what it does not fit, and how the generated market data it reads was
 * initialised, and it names the knowledge page that owns the method.
 *
 * The version means what the series' derivation_config_version means for the
 * kind. For a kind whose configuration is the method itself, such as
 * IR_VOL_DERIVATION, it is the method's version, and a note is written for each
 * version a value can carry. For a kind whose configuration is a blueprint or a
 * curve config, such as IR_VOL_SURFACE_CALIBRATION, the stamped version is the
 * config's, which says nothing about the method, so the note is written once at
 * version 0 and stands for every config version of the kind.
 *
 * A derived series whose kind and version have no note is refused at write, so no
 * value exists whose limits nobody can read. OBSERVED is not a derivation and
 * needs no note. Managed by the system tenant, like other refdata code tables.
 */
struct derivation_method_note final {
    /**
     * @brief Version number for optimistic locking and change tracking.
     */
    int version = 0;

    /**
     * @brief Tenant identifier for multi-tenancy isolation.
     */
    utility::uuid::tenant_id tenant_id = utility::uuid::tenant_id::system();

    /**
     * @brief The derivation kind the note explains, a code of the derivation kind table.
     */
    std::string derivation_kind;

    /**
     * @brief The version a derived series stamps as its derivation_config_version, or 0 for a note
     * that stands for every version of a kind whose stamped version is a config's rather than the
     * method's.
     */
    int method_version{};

    /**
     * @brief The method's name as a page shows it.
     */
    std::string name;

    /**
     * @brief What the method rests on: the model, the authored numbers and the inputs it takes as
     * given.
     */
    std::string assumptions;

    /**
     * @brief What the method's values can be used for.
     */
    std::string fits;

    /**
     * @brief What the method's values cannot be trusted for.
     */
    std::string does_not_fit;

    /**
     * @brief How the market data the method reads was initialised, so a simulated value's limits
     * follow from its start.
     */
    std::string initialisation;

    /**
     * @brief The repository path of the knowledge page that owns the method, such as
     * doc/knowledge/architecture/synthetic_generation_of_fixings.org. The note links to it for
     * everything it does not say; the published site keeps the repository's paths, so a screen
     * turns the path into the page's address.
     */
    std::string knowledge_page;

    /**
     * @brief Username of the person who last modified this derivation method note.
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
    friend bool operator==(const derivation_method_note&, const derivation_method_note&) = default;
};

/**
 * @brief Dispatch-key identifier for derivation_method_note, e.g. for the
 * generic history-diff request and action registries. Single source
 * of truth: every call site spells entity_type_of(value) regardless
 * of which entity it holds.
 */
[[nodiscard]] constexpr std::string_view entity_type_of(const derivation_method_note&) {
    return "ores.refdata.derivation_method_note";
}

}

#endif
