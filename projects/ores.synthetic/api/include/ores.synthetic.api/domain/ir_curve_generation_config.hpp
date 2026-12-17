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
#ifndef ORES_SYNTHETIC_API_DOMAIN_IR_CURVE_GENERATION_CONFIG_HPP
#define ORES_SYNTHETIC_API_DOMAIN_IR_CURVE_GENERATION_CONFIG_HPP

#include "ores.utility/uuid/tenant_id.hpp"
#include <boost/uuid/uuid.hpp>
#include <chrono>
#include <string>
#include <string_view>

namespace ores::synthetic::domain {

/**
 * @brief Configuration for generating a synthetic IR curve from a short-rate process.
 *
 * A typed sub-configuration owned by a market_data_generation_config. Describes
 * how to synthesise a single currency+index interest-rate curve: which
 * short-rate process drives it (vasicek/cox_ingersoll_ross/hull_white/
 * two_factor_gaussian, per ores.analytics.quant's i_yield_curve_process
 * engines) and that process's parameters, stored row-based as
 * ir_curve_generation_config_process_parameter_value children joined onto the
 * yield_curve_process_parameter_definition catalogue -- so a new process
 * type or parameter is seed data, not a schema change. The actual instrument
 * grid (which tenors to publish at which role) is held separately as ordered
 * ir_curve_template_entry rows, the same one-config-many-children shape
 * fx_spot_generation_config uses for its gmm_component rows. Scoped to a
 * tenant and a party.
 *
 * A config may instead derive its rate from the currency's overnight curve,
 * for a term index no publisher quotes: rate_source says which shape it
 * takes, and a spread index states the spread and who states it. The fixing
 * generator reads the rule on the config and computes the rate from the curve
 * itself: the compounded overnight forward over the term, or the overnight rate
 * plus the stated spread. A derived config states no index rate on the run's
 * board, because it runs no curve of its own.
 */
struct ir_curve_generation_config final {
    /**
     * @brief Version number for optimistic locking and change tracking.
     */
    int version = 0;

    /**
     * @brief Tenant identifier for multi-tenancy isolation.
     */
    utility::uuid::tenant_id tenant_id = utility::uuid::tenant_id::system();

    /**
     * @brief Surrogate UUID uniquely identifying this configuration.
     */
    boost::uuids::uuid id;

    /**
     * @brief Owning party (legal entity) this configuration belongs to.
     */
    boost::uuids::uuid party_id;

    /**
     * @brief Parent market_data_generation_config this sub-config belongs to.
     */
    boost::uuids::uuid config_id;

    /**
     * @brief Currency this curve is denominated in (soft FK to currencies).
     */
    std::string currency_code;

    /**
     * @brief Floating-rate index family this curve represents, one of the codes of
     * [[id:A6051CE4-29B2-4D05-A0FF-40ED1FD3C31D][ir_curve_index_family]], such as sofr, euribor or
     * hibor, stored as a fixed lower-case token rather than the full ISDA/ORE code the predecessor
     * index_name column held ("USD-SOFR") -- currency_code already carries the currency half of
     * that pair. The insert trigger checks the family and the tenor together against the catalogue.
     * The (currency_code, index_family) pair names an overnight_index_convention or
     * ibor_index_convention, whose own id is currency_code + "-" + upper(index_family); the feed
     * itself reads no convention, so a curve whose pair has no convention seeded still ticks.
     */
    std::string index_family;

    /**
     * @brief Tenor of this curve's floating-rate index (references tenor.code, e.g. "3M", "6M").
     * The family's row in [[id:A6051CE4-29B2-4D05-A0FF-40ED1FD3C31D][ir_curve_index_family]] says
     * which tenors it admits: empty for an overnight curve, a tenor for a term curve, which
     * projects off its currency's overnight curve, and its one dated tenor, such as SOFR's "FOMC",
     * for a meeting-dated curve whose template entries resolve to meeting-dated pillars 1F..8F via
     * tenor_resolution. The insert trigger applies the rule with
     * ores_synthetic_validate_ir_curve_index_family_tenor_fn. The tenor of the index is the tenor
     * identity field of the oresmd series the curve's pillars land in ("1D" for an overnight index,
     * this column otherwise); see [[id:C3E053CA-0D4B-480B-9119-E11530160EC1][oresmd: ORE Studio
     * Market Data URI]]. Empty string, not SQL NULL: the codegen used here has no true-nullable
     * text support. Not DB-FK-validated against tenor, matching the precedent set by
     * ir_curve_template_entry's own start_tenor_code/end_tenor_code (also soft FKs to tenor.code,
     * resolved only at the application layer via ores.refdata.api/domain/tenor_resolution.hpp, not
     * a DB trigger -- tenor.org itself emits no single-argument validator function to reuse).
     */
    std::string tenor;

    /**
     * @brief Whether this curve discounts cashflows, projects a floating index's forward rate, or
     * both (discount/projection/self_discounting). The oresmd grammar holds no role, so the role is
     * this config's own data. Defaults to self_discounting for backward-compatible seed data (the
     * shape every existing synthetic IR curve config already assumes: one curve serving both
     * purposes). Fixed 3-value vocabulary intrinsic to this record, not a reference to another
     * entity -- no soft FK, validated by a plain SQL check rather than a lookup-table trigger. The
     * collision check compares the series a feed publishes into and not the role, so a discount
     * config and a projection config of one currency and index tenor publish the same series and
     * cannot run together.
     */
    std::string role = "self_discounting";

    /**
     * @brief Short-rate process engine driving this curve (references
     * yield_curve_process_type.code: VASICEK, COX_INGERSOLL_ROSS, HULL_WHITE, or
     * TWO_FACTOR_GAUSSIAN) -- selects among ores.analytics.quant's i_yield_curve_process engines.
     * The engine's parameters are not stored as columns on this record; each process type has a
     * yield_curve_process_parameter_definition catalogue (name, description, min/max, defaults) and
     * this config's values live as ir_curve_generation_config_process_parameter_value rows, one per
     * parameter, joined onto the definitions at feed-start time by
     * map_parameters_to_yield_curve_process() -- the same one-config- many-children shape
     * fx_spot_generation_config uses for its gmm_component rows. Adding a new process type (or
     * parameter) is therefore purely seed data: no ALTER TABLE, no codegen.
     */
    std::string process_type = "VASICEK";

    /**
     * @brief Number of synthetic ticks (curve publications) produced per hour.
     */
    int ticks_per_hour = 0;

    /**
     * @brief Whether the configuration is startable at all -- manually or automatically.
     * =enabled=false= means retired/disabled: neither auto-start nor a manual Start action may
     * start it. Orthogonal to auto_start (see below), which further restricts which of the enabled
     * configs actually start on their own.
     */
    bool enabled = false;

    /**
     * @brief Whether this config starts automatically when the service comes up, as opposed to
     * manual-start-only. Orthogonal to enabled: a config can be =enabled=true, auto_start=false=
     * (valid, manually startable, but never auto-started -- e.g. a legacy/alternate-index variant
     * living alongside a currency's primary config so the two never silently fight over the same
     * published qualifier at boot). Starting a feed -- whether auto-start-at-boot or a manual Start
     * -- is rejected outright if another feed is already running for the same (currency_code,
     * index_family, tenor) tuple *and the same* role; nothing auto-disables the running one, so
     * switching requires an explicit Stop then Start.
     */
    bool auto_start = false;

    /**
     * @brief Where this curve's starting short rate comes from. "fixed" is the initial_rate
     * parameter value as entered in the parameter rows. "fixing" is the newest public overnight
     * rate of the curve's currency, read under the IR class's calibration policy; a curve whose
     * currency no source publishes keeps its initial_rate, and its start record says why.
     */
    std::string price_source = "fixed";

    /**
     * @brief Where this curve's index rate comes from, for the tenor the config names: process is
     * the short-rate process's own pillar at that tenor, the shape every existing config has.
     * compounded_overnight states the rate as the forward the currency's overnight curve implies
     * over the term, which is how a term index such as SOFR 1M is fixed. overnight_plus_spread
     * states the overnight rate plus derived_spread_basis_points, which is how a term index no
     * publisher quotes, such as EYTIBOR 3M, is fixed.
     *
     * A derived config names no driver: its currency has one funding config, and that curve is the
     * one the rate is read from. It carries no process parameters of its own either, since it runs
     * none.
     */
    std::string rate_source = "process";

    /**
     * @brief The spread over the overnight rate, in basis points, that overnight_plus_spread adds.
     * Zero on every other kind of config.
     */
    double derived_spread_basis_points = 0.0;

    /**
     * @brief Who states the spread: the publisher's published quotation, the market convention that
     * fixes it, or the decision that set it. Empty unless rate_source is overnight_plus_spread,
     * because a spread without its source is a number nobody can check.
     */
    std::string derived_spread_source;

    /**
     * @brief The cross-currency basis of the curve's currency against USD, in basis points: the
     * spread over the curve's own index that a swap against USD overnight flat pays, and negative
     * where that leg receives less than its index, as EUR's does. The feed sets the zero rate of
     * the currency's USD-collateral curve this far above its own and prices the XCCY pillars of its
     * template off that curve, so each quote is close to this basis and the quotes and the curve
     * the batch reads come from one process. Zero on a curve with no XCCY pillar.
     */
    double xccy_basis_basis_points = 0.0;

    /**
     * @brief Who states the basis: the publication or decision it was read from. Empty when
     * xccy_basis_basis_points is zero, because a basis without its source is a number nobody can
     * check.
     */
    std::string xccy_basis_source;

    /**
     * @brief Free-text description of what this configuration represents -- what regime/index it
     * targets, and, for a legacy index (e.g. USD LIBOR-3M, EONIA), that it is
     * historical/discontinued and why it is still offered (testing pre-cessation scenarios). Shown
     * in the Detail dialog and list views rather than left to a bare currency/index code to explain
     * itself.
     */
    std::string description;

    /**
     * @brief Payment frequency for a Swap curve-template entry's fixed leg (references
     * ores.refdata.payment_frequency.code), used to build the strip of intermediate payment dates
     * between spot and maturity that curve_instrument_pricer::swap_par_rate() needs. Not consulted
     * for Deposit/FRA entries, which have no intermediate schedule.
     */
    std::string fixed_leg_payment_frequency_code = "Annual";

    /**
     * @brief Stable source name carried as provenance of published ticks/observations (e.g.
     * "synthetic.realistic.usdsofr") and as the NATS subject suffix
     * (synthetic.v1.ops.tick.ir_curve.<source_name>) -- mirrors
     * fx_spot_generation_config.source_name exactly: namespaced by collection only (so two
     * collections' same currency+index never collide), editable, defaulting to a derived value at
     * publish/save time rather than parsed back out of currency_code/index_family/tenor at every
     * consumer (the earlier approach, replaced by this column).
     */
    std::string source_name;

    /**
     * @brief The folder this curve lives under (the instrument-type folder, e.g. "IR Curves",
     * nested under an asset-class folder under this curve's owning collection). Real, queryable
     * hierarchy position -- not parsed out of source_name, which stays a display/NATS-subject
     * string. Nullable for now: only the publish-from-dq path populates it; manual creation doesn't
     * yet resolve/create folders -- follow-up work. Mirrors fx_spot_generation_config.folder_id
     * exactly.
     */
    std::optional<boost::uuids::uuid> folder_id;

    /**
     * @brief The asset class the feed belongs to (soft FK to asset_class_code.code): Every IR curve
     * feed is interest_rates. A screen filters the feeds by it. The catalogue
     * ores.refdata.asset_class_catalogue declares the codes.
     */
    std::string asset_class_code = "interest_rates";

    /**
     * @brief How the feed's ticks arrive. "periodic" gives equal gaps, "poisson" gives exponential
     * gaps and "hawkes" gives gaps that cluster. The long-run mean rate is ticks_per_hour in every
     * mode, so switching mode changes only how the same load is spread in time.
     */
    std::string arrival_mode = "periodic";

    /**
     * @brief For "hawkes": how much one tick raises the rate of the next, as the expected number of
     * further ticks. At least zero and strictly below one; one or more has no stationary rate and
     * is refused. Ignored by the other modes.
     */
    double branching_ratio = 0.0;

    /**
     * @brief For "hawkes": how fast a burst fades, in units of one over a second, so a value means
     * the same thing at any tick rate. Finite and strictly positive. Ignored by the other modes.
     */
    double decay = 1.0;

    /**
     * @brief How strongly the market-wide arrival factor moves this row, where one is the average
     * series and a value below one makes it calmer than the market. Finite and strictly positive.
     * It does nothing until the market factor lands; a value of one leaves today's behaviour
     * unchanged.
     */
    double sensitivity = 1.0;

    /**
     * @brief Username of the person who last modified this IR curve generation config.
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
    friend bool operator==(const ir_curve_generation_config&,
                           const ir_curve_generation_config&) = default;
};

/**
 * @brief Dispatch-key identifier for ir_curve_generation_config, e.g. for the
 * generic history-diff request and action registries. Single source
 * of truth: every call site spells entity_type_of(value) regardless
 * of which entity it holds.
 */
[[nodiscard]] constexpr std::string_view entity_type_of(const ir_curve_generation_config&) {
    return "ores.synthetic.ir_curve_generation_config";
}

}

#endif
