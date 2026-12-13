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
#ifndef ORES_MARKETDATA_API_DOMAIN_SURFACE_RESOLUTION_HPP
#define ORES_MARKETDATA_API_DOMAIN_SURFACE_RESOLUTION_HPP

#include "ores.utility/uuid/tenant_id.hpp"
#include <boost/uuid/uuid.hpp>
#include <chrono>
#include <string>
#include <string_view>

namespace ores::marketdata::domain {

/**
 * @brief A party's resolution of a finding of a volatility surface at an as-of.
 *
 * A calibration states its findings beside its candidate: a cell or a pillar
 * beyond the tolerance, an arbitrage, a point no contributor quoted. A trader who
 * reads them resolves each one. This record is one such resolution: it names the
 * surface by the kind of its blueprint and the blueprint itself, the as-of of the
 * calibration it applies to, the kind of resolution and the point it acts on.
 *
 * A calibration of the blueprint at the as-of reads every resolution that stands
 * for them and applies it, so a rerun at the same as-of gives the resolved
 * candidate. That candidate is published as any other is, through an approval
 * request a second person decides: the publish is the check on the resolutions,
 * so a resolution needs no approval of its own.
 *
 * Who recorded the resolution and why are the row's own audit columns:
 * modified_by names the person, and change_reason_code and
 * change_commentary give a reason of the surface category in that person's
 * words. A resolution is withdrawn by deleting its row. The act that withdraws it
 * first writes a version with the reason for the withdrawal, so the history keeps
 * who withdrew it and why as well as who recorded it.
 *
 * The kind of resolution says what target names:
 *
 * - exclude_quote leaves one quote out of the fit. For a swaption surface,
 *   target is the oresmd address of the quote's point, as the source series
 *   states it. An FX pillar mixes the quotes of several series that share one
 *   address, so for an FX surface target names the series and the pillar, as
 *   ~series=<series id>&point=1Y/25RR~, and the pillar is mixed from the other
 *   sources.
 * - roll_forward writes the last published surface in place of a fit. It acts
 *   on the whole surface, so target is empty.
 * - override_mark writes the trader's mark at one point of the surface, in
 *   place of what the fit states there or where the quotes state nothing.
 *   target is the oresmd address of the point, as the surface's output series
 *   writes it, and value is the mark.
 *
 * - pin_parameter keeps one parameter of a cell's smile at the trader's value
 *   while the fit searches the rest. target names the cell and the parameter,
 *   as =expiry=10Y&term=2Y&parameter=rho=, and value is the pinned value. A
 *   rho or a psi can be pinned; the level is the at-the-money point, which an
 *   override marks.
 * - switch_source fits the surface from another series the party holds in
 *   place of the blueprint's source, such as a second vendor's quotes on a day
 *   the usual vendor fails. target is the id of the chosen series, which quotes
 *   the same thing as the blueprint's source. One switch stands for a
 *   calibration at a time.
 *
 * Only an override and a pin state a value; every other kind holds zero. An
 * override's value is a volatility, so it is above zero; a pinned rho may be
 * zero or below.
 *
 * The blueprint, the as-of and the target are the natural key, so one point of
 * one calibration carries one resolution, and the whole surface carries one. Two
 * resolutions of the same point would contradict each other.
 *
 * The reason is a change reason of the surface category. The act that records
 * a resolution holds that rule, and the table does not, so a system write such as
 * a test fixture may state a reason of its own.
 */
struct surface_resolution final {
    /**
     * @brief Version number for optimistic locking and change tracking.
     */
    int version = 0;

    /**
     * @brief Tenant identifier for multi-tenancy isolation.
     */
    utility::uuid::tenant_id tenant_id = utility::uuid::tenant_id::system();

    /**
     * @brief Surrogate UUID identifying this row.
     */
    boost::uuids::uuid id;

    /**
     * @brief The blueprint of the surface: an ir_vol_surface_blueprint or an
     * fx_vol_surface_blueprint (in ores.refdata), as surface_kind says.
     */
    boost::uuids::uuid blueprint_id;

    /**
     * @brief The as-of of the calibration the resolution applies to.
     */
    std::chrono::system_clock::time_point as_of;

    /**
     * @brief The point the resolution acts on, as its kind says: the oresmd address of an excluded
     * quote, and empty for a resolution of the whole surface.
     */
    std::string target;

    /**
     * @brief What the resolution does: exclude_quote or roll_forward.
     */
    std::string resolution_kind;

    /**
     * @brief The party that owns the blueprint, and so the surface.
     */
    boost::uuids::uuid party_id;

    /**
     * @brief The kind of the blueprint: ir_vol_surface or fx_vol_surface.
     */
    std::string surface_kind;

    /**
     * @brief The mark an override writes at its point, as a volatility in the surface's own
     * quotation, or the value a pin keeps. Zero for every other kind.
     */
    double value{};

    /**
     * @brief Username of the person who last modified this surface resolution.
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
    friend bool operator==(const surface_resolution&, const surface_resolution&) = default;
};

/**
 * @brief Dispatch-key identifier for surface_resolution, e.g. for the
 * generic history-diff request and action registries. Single source
 * of truth: every call site spells entity_type_of(value) regardless
 * of which entity it holds.
 */
[[nodiscard]] constexpr std::string_view entity_type_of(const surface_resolution&) {
    return "ores.marketdata.surface_resolution";
}

}

#endif
