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
#ifndef ORES_REFDATA_API_DOMAIN_IR_CURVE_BOOTSTRAP_CONFIG_HPP
#define ORES_REFDATA_API_DOMAIN_IR_CURVE_BOOTSTRAP_CONFIG_HPP

#include "ores.utility/uuid/tenant_id.hpp"
#include <boost/uuid/uuid.hpp>
#include <chrono>
#include <optional>
#include <string>
#include <string_view>

namespace ores::refdata::domain {

/**
 * @brief The recipe that bootstraps one raw instrument grid into a discount curve -- source series,
 * family role, build order, interpolation, day-count, split tenor.
 *
 * Records *how* a curve is bootstrapped as a named, inspectable
 * artefact -- the "curve template" concept
 * [[id:A26CFA71-21C0-4E98-ABC4-25F0EAD517E3][Multicurve Management]] calls for. Owned by
 * ores.refdata, matching where every other recipe/config entity lives in this codebase
 * (crm_topology_config, curve_role, tenor), not ores.marketdata,
 * which owns only the generic value store the bootstrap output is
 * written into.
 *
 * output_series_id is a soft, cross-component reference into
 * ores.marketdata's market_series table -- the official curve series
 * this config publishes into -- deliberately not a hard FK constraint,
 * matching the same soft-reference principle already used for
 * market_series.derivation_config_id: the referenced table lives in a different
 * component/schema. The caller names an existing market_series row when it
 * creates the config, and the column is never null -- there is no "not yet
 * published" state to guard against.
 *
 * It is chosen and not minted, decided 2026-10-28 when the blueprint screens were
 * built. The draft had the owning service mint the series from the config's own
 * fields, which it cannot: a curve's oresmd URI carries the index name
 * (DISCOUNT/RATE/USD/USD-SOFR-FOMC) and the config holds the currency and the
 * index tenor and not the index, so no operation can compose the identity the
 * record is keyed by. A desk therefore points a new recipe at a series it already
 * holds, which is also what makes the column usable as the sole natural key.
 *
 * The config names no *input* series. Its pillars are the input: each pillar
 * carries the start and end tenor codes of the quote that fills it, and
 * curve_republish_service derives that quote's ORE key from the config's own
 * currency and the pillar's resolved dates, so a pillar is read from the series
 * the feed's tick for that pillar landed in. A raw-grid reference would be a
 * second spelling of the same input, with nothing keeping the two in step.
 *
 * curve_family_role (FUNDING/PROJECTION) and
 * discount_curve_config_id (self-referencing, null for FUNDING) encode
 * [[id:7CB0024B-84FB-4AE0-ADF2-763079E888D5][Multi-Curve Construction]]'s Funding-before-Projection
 * build-order dependency as data: a PROJECTION config's discount_curve_config_id must point at a
 * FUNDING config (strict two-tier, no chaining -- Multi-Curve Construction names
 * basis-linked/cyclic Projection dependencies as an explicit out-of-scope modelling gap, not
 * something this design should silently permit), and must not reference itself.
 *
 * funding_basis_code states what the discounting cash of the family earns, and
 * together with currency_code it is the family key: a currency holds one family
 * per basis its market quotes. The vocabulary is
 * [[id:f9945224-7199-47ca-9897-a67c0c4105c4][The funding basis of a curve family]].
 * A FUNDING row states the basis its own cash earns; a PROJECTION row states
 * the basis of the anchor it names, and the insert trigger holds the two equal,
 * because the members of a family share one anchor and therefore share its basis.
 * A projection that stated another basis would be a member of a family whose
 * anchor it does not read.
 *
 * interpolation_method and curve_family_role are small,
 * fixed-vocabulary fields intrinsic to this record (not references to
 * another entity), following the same plain-check-constraint pattern
 * ir_curve_generation_config.role's 'self_discounting'/discount/
 * projection vocabulary already establishes -- no lookup table for a
 * handful of values with no independent lifecycle of their own.
 * day_count_convention references the existing
 * day_count_fraction_type reference table. split_tenor_code
 * references tenor.code, following the same soft (undeclared,
 * documentation-only) tenor reference ir_curve_template_entry's own
 * start_tenor_code/end_tenor_code already use -- tenor validation
 * happens through the tenor_resolution machinery at the application
 * layer, not a per-consumer DB-level FK, consistent with that sibling
 * entity. For a single-segment interpolation_method, split_tenor_code
 * is a genuine value (the curve's own last pillar's end_tenor_code),
 * not a fabricated sentinel -- matching the spirit of
 * ir_curve_template_entries's own 'SPOT' tenor, which its own doc
 * comment is explicit isn't a sentinel hack either.
 */
struct ir_curve_bootstrap_config final {
    /**
     * @brief Version number for optimistic locking and change tracking.
     */
    int version = 0;

    /**
     * @brief Tenant identifier for multi-tenancy isolation.
     */
    utility::uuid::tenant_id tenant_id = utility::uuid::tenant_id::system();

    /**
     * @brief Surrogate UUID uniquely identifying this bootstrap config.
     */
    boost::uuids::uuid id;

    /**
     * @brief Soft reference to the official, bootstrapped-curve market_series (in ores.marketdata)
     * this config publishes into, named by the caller from the series its desk already holds. The
     * sole natural key: exactly one active bootstrap config, tenant-wide, may produce any given
     * output series -- not merely one per party, since two different parties must not each be able
     * to claim the same output series.
     */
    boost::uuids::uuid output_series_id;

    /**
     * @brief Owning party (legal entity) this bootstrap config belongs to. Set server-side from the
     * authenticated session, enforced by RLS. Deliberately *not* part of the natural key below:
     * uniqueness on output_series_id is enforced tenant-wide, not per-party -- two different
     * parties must not each be able to hold an active config claiming the same output series.
     */
    boost::uuids::uuid party_id;

    /**
     * @brief The record's display name, as a person writes it: a short handle such as USD-SOFR-ACME
     * that tells one blueprint from another in a list, a breadcrumb or a record header. It is typed
     * by the caller and never derived: the web browser does not parse the output series' oresmd URI
     * for a name, and no operation composes one from the config's own fields.
     *
     * Unique per tenant and per party among the active rows, stated by the party_name index below.
     * It is the name and not the URI a person searches and sorts by.
     */
    std::string name;

    /**
     * @brief References currency.iso_code -- the currency this curve's pillars are quoted in, and
     * the one segment of a pillar's ORE key the pillar itself cannot supply: a pillar carries tenor
     * codes and a role, so a reader resolving a pillar to its series has to be told the currency
     * the key is written in.
     */
    std::string currency_code;

    /**
     * @brief The tenor of the floating-rate index this curve stands for, as a period such as 1D for
     * an overnight index or 6M for a term index. It is the second segment a pillar cannot supply: a
     * pillar carries tenor codes and a role, and a series of the curve is named by the currency,
     * the pillar's start and the index tenor (the tenor identity field of the ir_swap series in
     * [[id:C3E053CA-0D4B-480B-9119-E11530160EC1][oresmd: ORE Studio Market Data URI]]). A reader
     * resolving a pillar to its series is told the tenor here, so a EURIBOR 3M curve and a EURIBOR
     * 6M curve of one currency read two series and not one.
     */
    std::string index_tenor;

    /**
     * @brief Whether this config bootstraps the discounting anchor curve of its family (FUNDING) or
     * a dependent curve discounted off one (PROJECTION) -- see
     * [[id:6EA42D11-94F4-4D3A-9A51-024EC56EFC44][Funding and Projection Curves]]. Fixed 2-value
     * vocabulary intrinsic to this record, not a reference to another entity -- no soft FK,
     * validated by a plain SQL check.
     */
    std::string curve_family_role = "FUNDING";

    /**
     * @brief What the cash this curve's discounting anchor earns is invested at, and with
     * currency_code the key of its family: OIS, the currency's own overnight index; USD, USD
     * overnight collateral; UNSECURED, the currency's unsecured interbank rate; or ONSHORE-<JUR>,
     * the restricted cash of one jurisdiction, where <JUR> is its ISO 3166-1 alpha-2 code. The
     * vocabulary is [[id:f9945224-7199-47ca-9897-a67c0c4105c4][The funding basis of a curve
     * family]]. Fixed vocabulary intrinsic to this record, not a reference to another entity -- no
     * soft FK, validated by a plain SQL check.
     *
     * Never empty, on either role. A FUNDING config that stated no basis would name no family, and
     * a PROJECTION config that did would leave its reader guessing which of its currency's families
     * it belongs to.
     */
    std::string funding_basis_code;

    /**
     * @brief Self-referencing: the FUNDING config this config's own pillars discount off during
     * bootstrap, when this config's own curve_family_role is PROJECTION. It is null when the role
     * is FUNDING, because a funding config discounts off nothing: there is no discount curve to
     * name and no sentinel standing in for one. Strict two-tier only (validated in the insert
     * trigger, not just shape-checked): the referenced config must itself have a curve_family_role
     * of FUNDING, and must not equal this config's own id. No code compares this column to a nil
     * UUID, because an absent discount curve is null and not the zero UUID.
     */
    std::optional<boost::uuids::uuid> discount_curve_config_id;

    /**
     * @brief The FUNDING config of another currency's OIS family that this anchor is placed
     * against: its FX forward and cross-currency basis pillars read that curve as the foreign
     * discount curve. Set exactly when the config is a FUNDING config whose funding_basis_code is
     * USD or ONSHORE-<JUR>, because only those anchors are solved from instruments that span two
     * currencies; null on every other config. A USD anchor names a USD curve. The insert trigger
     * checks that the referenced config is an active FUNDING config of the OIS basis in another
     * currency.
     */
    std::optional<boost::uuids::uuid> foreign_anchor_config_id;

    /**
     * @brief The FUNDING config of this currency's own OIS family whose curve projects the index
     * that the currency leg of a cross-currency basis swap pays. Set only on a config that names a
     * foreign_anchor_config_id, and needed only when its pillars hold a cross-currency basis swap;
     * an anchor solved from FX forwards alone leaves it null. The insert trigger checks that the
     * referenced config is an active FUNDING config of the OIS basis in the same currency.
     */
    std::optional<boost::uuids::uuid> index_curve_config_id;

    /**
     * @brief Interpolation method for discount factors between pillars (LOG_LINEAR_DISCOUNT,
     * CUBIC_SPLINE, or the two-segment FLAT_FORWARD_THEN_LOG_LINEAR the FOMC-dated short-end task
     * uses). Fixed vocabulary intrinsic to this record, not a reference to another entity.
     */
    std::string interpolation_method = "LOG_LINEAR_DISCOUNT";

    /**
     * @brief References day_count_fraction_type.code (e.g. A360, A365) -- the day-count convention
     * applied per pillar during bootstrap.
     */
    std::string day_count_convention;

    /**
     * @brief References tenor_convention.code -- the convention this curve's pillars resolve their
     * dates under (e.g. RATES_SPOT_FOMC for the meeting-dated short end, whose tenors step through
     * a schedule, and RATES_SPOT_FORWARD for a curve that steps by anchor offsets).
     *
     * The config that owns the pillars owns the convention. It used to be guessed from the source
     * series' qualifier, where a -FOMC suffix meant the schedule-step convention: that put how a
     * curve is built at the mercy of how one of its series happens to be spelled, and it stopped
     * working when the series' identity became the ORE key its points project to. A config whose
     * series carry no such suffix still has to name it.
     */
    std::string tenor_convention_code;

    /**
     * @brief References tenor.code -- the pillar tenor at which this curve transitions from a
     * short-end interpolation segment to a continuous long-end one. For a single-segment
     * interpolation_method, this equals the curve's own last pillar's end_tenor_code (a genuine
     * value, not a sentinel). Soft reference, undeclared at the DB level -- matching
     * ir_curve_template_entry's own start_tenor_code/ end_tenor_code tenor references, validated
     * through the tenor_resolution machinery at the application layer.
     */
    std::string split_tenor_code;

    /**
     * @brief Username of the person who last modified this IR curve bootstrap config.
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
    friend bool operator==(const ir_curve_bootstrap_config&,
                           const ir_curve_bootstrap_config&) = default;
};

/**
 * @brief Dispatch-key identifier for ir_curve_bootstrap_config, e.g. for the
 * generic history-diff request and action registries. Single source
 * of truth: every call site spells entity_type_of(value) regardless
 * of which entity it holds.
 */
[[nodiscard]] constexpr std::string_view entity_type_of(const ir_curve_bootstrap_config&) {
    return "ores.refdata.ir_curve_bootstrap_config";
}

}

#endif
