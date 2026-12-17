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
#ifndef ORES_REFDATA_API_DOMAIN_IR_VOL_SURFACE_BLUEPRINT_HPP
#define ORES_REFDATA_API_DOMAIN_IR_VOL_SURFACE_BLUEPRINT_HPP

#include "ores.utility/uuid/tenant_id.hpp"
#include <boost/uuid/uuid.hpp>
#include <chrono>
#include <string>
#include <string_view>

namespace ores::refdata::domain {

/**
 * @brief The recipe a calibration fits one interest rate volatility surface by -- currency,
 * volatility type and shift, smile model, expiry interpolation, source series and output grid.
 *
 * Records *how* one interest rate volatility surface is built, as a named, inspectable
 * recipe, the swaption counterpart of fx_vol_surface_blueprint. It states what is done
 * with the quotes: the smile model fitted at each expiry and term, how the fitted
 * expiries are joined, the grid the surface is written on, and the series it is written
 * to.
 *
 * A currency's swaption quotes are *one series*. The derived source keeps them under
 * =oresmd://ir/USD?type=series&instrument=swaption&quote=rate_nvol=, one point per expiry,
 * term and strike level, and a vendor's imported swaptions land in a series of the same
 * shape. source_series_id names the series this blueprint reads, so a party chooses
 * whose quotes it calibrates from -- the platform's own arithmetic or a vendor's -- and a
 * blueprint that reads nothing calibrates nothing.
 *
 * output_series_id is a soft, cross-component reference into ores.marketdata's
 * market_series: the ir_vol_surface series the calibration alone writes. As for the FX
 * blueprint, it is chosen and not minted, and it is the sole natural key, so exactly one
 * active blueprint, tenant-wide, writes any given surface series.
 *
 * smile_model and expiry_interpolation are small, fixed vocabularies intrinsic to the
 * record, held by check constraints. volatility_type says what the quotes are: a normal
 * volatility (nvol), a log-normal one (lnvol) or a shifted log-normal one (slnvol);
 * shift is the displacement a shifted log-normal quote is stated against and zero for
 * the other two.
 *
 * The output grid is three lists, the expiries and the terms as tenor codes and the strike
 * levels in the derived source's notation (ATM, +1, -2), each separated by commas:
 * the grid is a property of the recipe, read whole by the calibration and never addressed
 * one point at a time, so it has no table of its own.
 *
 * A cap and floor surface is the second kind of interest rate surface. Its quotes are one
 * series for each index, under
 * =oresmd://ir/USD?type=series&instrument=capfloor&quote=rate_nvol&index_name=USD-LIBOR-1M&index_tenor=1M&atm=0&relative=0=,
 * one point per maturity and absolute strike. Its blueprint publishes the quotes it reads as
 * they are, under the pass_through smile model, and names its grid in the same three lists:
 * the cap maturities as the expiries, the index tenor as the single term, and the absolute
 * strikes as the strike levels.
 */
struct ir_vol_surface_blueprint final {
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
     * @brief Soft reference to the ir_vol_surface market_series (in ores.marketdata) the
     * calibration writes, named by the caller from the series its desk holds. The sole natural key.
     */
    boost::uuids::uuid output_series_id;

    /**
     * @brief Owning party (legal entity) this blueprint belongs to. Set server-side from the
     * authenticated session, enforced by RLS. Not part of the natural key: the output series is
     * unique tenant-wide.
     */
    boost::uuids::uuid party_id;

    /**
     * @brief The record's display name, as a person writes it, such as USD-SWAPTION-DESK. Typed by
     * the caller and never derived. Unique per tenant and per party among the active rows.
     */
    std::string name;

    /**
     * @brief The currency whose surface this is, the ir_vol_surface series' subject.
     */
    std::string currency_code;

    /**
     * @brief What the quotes are: nvol, a normal volatility; lnvol, a log-normal one; or slnvol, a
     * log-normal one against the shift.
     */
    std::string volatility_type;

    /**
     * @brief The displacement a shifted log-normal quote is stated against, and zero for a normal
     * or a log-normal one.
     */
    double shift{};

    /**
     * @brief The model fitted at each expiry and term. normal_essvi fits an eSSVI slice in total
     * normal variance over the strike's distance from the forward, the smile the latent swaption
     * surface generates and an FX surface is read in. pass_through fits nothing: the surface is the
     * source's quotes at the points of the grid, as a cap and floor surface is published.
     */
    std::string smile_model;

    /**
     * @brief How the fitted expiries are joined: linear_total_variance, linear in total variance at
     * a fixed strike measure, or flat_forward_variance, constant forward variance between expiries.
     */
    std::string expiry_interpolation;

    /**
     * @brief Soft reference to the market_series (in ores.marketdata) the quotes are read from: the
     * currency's swaption series, which holds every expiry, term and strike level the grid names.
     */
    boost::uuids::uuid source_series_id;

    /**
     * @brief The output grid's expiries as tenor codes, separated by commas, such as
     * 1M,3M,6M,1Y,2Y; a cap and floor surface's maturities.
     */
    std::string output_expiries;

    /**
     * @brief The output grid's swap tenors as tenor codes, separated by commas, such as 2Y,5Y,10Y;
     * a cap and floor surface's index tenor, as 1M.
     */
    std::string output_terms;

    /**
     * @brief The output grid's strike levels in the derived source's notation, separated by commas:
     * ATM for the money and a whole standard deviation for a wing, such as -1,ATM,+1; a cap and
     * floor surface's absolute strikes, as 0.01,0.02.
     */
    std::string output_strike_levels;

    /**
     * @brief Username of the person who last modified this interest rate volatility surface
     * blueprint.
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
    friend bool operator==(const ir_vol_surface_blueprint&,
                           const ir_vol_surface_blueprint&) = default;
};

/**
 * @brief Dispatch-key identifier for ir_vol_surface_blueprint, e.g. for the
 * generic history-diff request and action registries. Single source
 * of truth: every call site spells entity_type_of(value) regardless
 * of which entity it holds.
 */
[[nodiscard]] constexpr std::string_view entity_type_of(const ir_vol_surface_blueprint&) {
    return "ores.refdata.ir_vol_surface_blueprint";
}

}

#endif
