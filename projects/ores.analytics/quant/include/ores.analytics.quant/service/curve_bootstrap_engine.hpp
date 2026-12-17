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
#ifndef ORES_ANALYTICS_QUANT_SERVICE_CURVE_BOOTSTRAP_ENGINE_HPP
#define ORES_ANALYTICS_QUANT_SERVICE_CURVE_BOOTSTRAP_ENGINE_HPP

#include "ores.analytics.quant/export.hpp"
#include "ores.analytics.quant/service/day_count_calculator.hpp"
#include <chrono>
#include <stdexcept>
#include <string>
#include <vector>

namespace ores::analytics::quant::service {

/**
 * @brief The instrument classifications this engine can bootstrap -- a
 * strongly typed subset of ores.refdata.curve_role's DEPOSIT/FRA/SWAP
 * (its sentinel NONE is not a valid bootstrap pillar role and has no
 * enumerator here). Reference data reads its codes into these values in
 * ores.refdata.core's quant_codes mapping.
 */
enum class bootstrap_curve_role_code { DEPOSIT, FRA, SWAP, FX_FORWARD, XCCY_BASIS };

/**
 * @brief The interpolation methods this engine implements -- a strongly
 * typed subset of ores.refdata's interpolation_method.code.
 *
 * LOG_LINEAR_DISCOUNT and FLAT_FORWARD_THEN_LOG_LINEAR are mathematically
 * identical for pillar-to-pillar interpolation (see curve_bootstrap_engine's
 * own docs); CUBIC_SPLINE is recognised but not implemented and is
 * rejected at the point of use, not at parse time, so callers can
 * distinguish "unrecognised code" from "recognised but not yet supported".
 * Reference data reads its codes into these values in ores.refdata.core's
 * quant_codes mapping.
 */
enum class interpolation_method_code {
    LOG_LINEAR_DISCOUNT,
    FLAT_FORWARD_THEN_LOG_LINEAR,
    CUBIC_SPLINE
};

/**
 * @brief One pillar of the raw instrument grid a bootstrap config's pillar
 * list resolves to concrete dates -- the input to curve_bootstrap_engine.
 *
 * Tenor-code resolution (turning e.g. "SPOT"/"1Y" into calendar dates) is
 * deliberately not this engine's concern, matching how curve_instrument_pricer
 * itself only takes discount factors/year fractions, never tenor codes --
 * that resolution is a refdata/synthetic-side responsibility (see
 * ores.synthetic's ir_curve_template_resolver for the equivalent on the
 * generation side).
 */
struct ORES_ANALYTICS_QUANT_EXPORT bootstrap_pillar {
    /// Echoed back on the corresponding bootstrapped_point; the pillar's own
    /// end_tenor_code.
    std::string point_id;
    bootstrap_curve_role_code curve_role;
    /// The observed market rate this pillar must reprice to.
    double observed_rate = 0.0;
    /// Start of the instrument's accrual period (DEPOSIT/FRA); ignored for
    /// SWAP, which uses fixed_leg_dates instead.
    std::chrono::year_month_day start_date{};
    /// Maturity date; the date the solved discount factor is anchored to.
    std::chrono::year_month_day end_date{};
    /// SWAP only: every fixed-leg payment date, ascending, the last entry
    /// equal to end_date. Empty for DEPOSIT/FRA. Every date but the last
    /// must already be resolvable from a previously-bootstrapped point
    /// (i.e. coincide with the curve's own tenor grid) -- an intermediate
    /// date falling strictly between the last bootstrapped pillar and this
    /// pillar's own maturity creates a circular dependency (its discount
    /// factor would itself depend on this pillar's still-unsolved df_end)
    /// that only resolves via iterative root-finding, not implemented
    /// here; bootstrap() raises a clear error rather than attempting it.
    std::vector<std::chrono::year_month_day> fixed_leg_dates;
};

/// One bootstrapped point: the discount factor that reprices its pillar.
struct ORES_ANALYTICS_QUANT_EXPORT bootstrapped_point {
    std::string point_id;
    std::chrono::year_month_day date{};
    double discount_factor = 0.0;
};

/**
 * @brief What a curve placed against another currency reads.
 *
 * An FX_FORWARD pillar quotes forward points of the pair as the market
 * quotes it, F = S + points / fx_points_scale, and covered interest parity
 * places the curve against the foreign discount curve:
 * P(T) = P(start) * S / F * Pf(T) / Pf(start) when the foreign currency is
 * the base of the pair, so that S is in units of the currency per unit of
 * the foreign currency, and P(T) = P(start) * F / S * Pf(T) / Pf(start) when
 * the currency is the base.
 *
 * An XCCY_BASIS pillar quotes the spread over the currency's index on a
 * constant-notional basis swap against the foreign overnight rate flat. The
 * foreign leg is worth par on the foreign discount curve, so it reads no
 * curve, and the currency's leg, with both notional exchanges, is worth
 * zero: the forwards of the currency's index come from the domestic
 * projection curve and the cash flows discount on the curve being solved.
 */
struct ORES_ANALYTICS_QUANT_EXPORT cross_currency_curves {
    const std::vector<bootstrapped_point>* foreign_discount = nullptr;
    const std::vector<bootstrapped_point>* domestic_projection = nullptr;
    double fx_spot = 0.0;
    double fx_points_scale = 10000.0;
    bool domestic_is_base = false;
};

/**
 * @brief A PROJECTION config's pillar needed a point beyond what the
 * supplied external (FUNDING) discount curve covers, or no external curve
 * was supplied at all for a PROJECTION bootstrap.
 *
 * Distinct from std::invalid_argument (a caller programming error) --
 * this is the "fails/defers cleanly" signal the Funding-before-Projection
 * build order calls for: the caller (the future official-curve-republish
 * task) is expected to catch this and defer the bootstrap run, not treat
 * it as a bug.
 */
class ORES_ANALYTICS_QUANT_EXPORT discount_curve_required_error : public std::runtime_error {
public:
    using std::runtime_error::runtime_error;
};

/**
 * @brief Inverts curve_instrument_pricer's forward (discount-factor-in,
 * rate-out) functions: given observed pillar rates, solves tenor-by-tenor
 * for the discount factors that reprice every pillar.
 *
 * Two discounting regimes, chosen by whether an external curve is supplied.
 *
 * *Self-discounting.* With no external curve, every pillar's own developing
 * solution is used both to solve for and to discount subsequent pillars. The
 * swap's floating leg then telescopes to P(start) - P(end), and each pillar has
 * a closed-form solution.
 *
 * *Dual-curve.* With an external curve supplied -- the FUNDING curve a
 * PROJECTION config discounts off -- the forwards project off the curve being
 * solved while the cash flows discount on the external one. A deposit and a
 * forward rate agreement are unchanged, because both state a rate over one
 * accrual and imply a pure ratio of the projection curve's own factors. A swap
 * changes: its floating leg no longer telescopes, its par-rate identity has no
 * closed form, and the maturity factor is found by bisection, which is safe
 * because the gap against the fixed leg is monotone in it.
 *
 * Either way the external curve must already cover every date the run needs.
 * That build-order check is what makes a stale or missing funding curve fail
 * cleanly as a deferral rather than be read past its known range.
 */
class ORES_ANALYTICS_QUANT_EXPORT curve_bootstrap_engine {
public:
    /**
     * @brief Bootstraps @p pillars (in tenor order, short-end first) into
     * one discount factor per pillar.
     *
     * @param value_date The curve's own valuation/spot date; anchors
     *        discount_factor(value_date) = 1.0.
     * @param pillars Pillars in strictly increasing end_date order.
     * @param day_count_convention Applied uniformly to every pillar.
     * @param interpolation_method log_linear_discount and
     *        flat_forward_then_log_linear are mathematically identical
     *        for pillar-to-pillar interpolation (see class docs);
     *        cubic_spline is not yet implemented and throws.
     * @param discount_curve Required (must be non-null and cover every
     *        pillar's dates) when bootstrapping anything that isn't a
     *        self-contained curve -- pass nullptr only for a FUNDING
     *        config. Currently unused for actual dual-curve discounting
     *        (see class docs); its sole role today is the presence/
     *        coverage check, raising discount_curve_required_error when
     *        that check fails.
     * @param cross_currency Required by FX_FORWARD and XCCY_BASIS pillars:
     *        the foreign discount curve and the spot for FX_FORWARD, the
     *        domestic projection curve for XCCY_BASIS, each covering the
     *        pillar's dates. Raises discount_curve_required_error when a pillar needs
     *        a curve the input does not hold or cover.
     */
    static std::vector<bootstrapped_point>
    bootstrap(std::chrono::year_month_day value_date,
              const std::vector<bootstrap_pillar>& pillars,
              day_count_convention_code day_count_convention,
              interpolation_method_code interpolation_method,
              const std::vector<bootstrapped_point>* discount_curve = nullptr,
              const cross_currency_curves* cross_currency = nullptr);

    /**
     * @brief Interpolates the discount factor at @p query_date from a
     * sorted (ascending, by date) set of already-known @p points, using
     * @p interpolation_method.
     *
     * Exposed independently so the interpolation behaviour itself is
     * directly testable, not only indirectly through a full bootstrap run.
     */
    static double interpolate_discount_factor(const std::vector<bootstrapped_point>& points,
                                              std::chrono::year_month_day query_date,
                                              interpolation_method_code interpolation_method);
};

}

#endif
