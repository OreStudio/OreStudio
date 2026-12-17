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
#include "ores.analytics.quant/service/curve_bootstrap_engine.hpp"
#include "ores.analytics.quant/service/curve_instrument_pricer.hpp"
#include "ores.analytics.quant/service/day_count_calculator.hpp"
#include <cmath>
#include <magic_enum/magic_enum.hpp>
#include <stdexcept>
#include <string>
#include <string_view>

namespace ores::analytics::quant::service {

namespace {

bool is_supported_interpolation_method(interpolation_method_code method) {
    return method == interpolation_method_code::LOG_LINEAR_DISCOUNT ||
           method == interpolation_method_code::FLAT_FORWARD_THEN_LOG_LINEAR;
}

// ACT/365-fixed time metric for interpolation, deliberately independent of
// the per-instrument day_count_convention: interpolation needs a single,
// consistent notion of "how far apart" two dates are regardless of which
// accrual convention a given pillar's own rate uses.
double interpolation_time_metric(std::chrono::year_month_day a, std::chrono::year_month_day b) {
    return static_cast<double>((std::chrono::sys_days(b) - std::chrono::sys_days(a)).count()) /
           365.0;
}

const std::vector<bootstrapped_point>&
read_cross_curve(const std::vector<bootstrapped_point>* curve,
                 std::string_view what,
                 const bootstrap_pillar& pillar) {
    // The lambda dereferences curve, so it runs only after the null check below.
    const auto covers = [&](std::chrono::year_month_day d) {
        return std::chrono::sys_days(d) >= std::chrono::sys_days(curve->front().date) &&
               std::chrono::sys_days(d) <= std::chrono::sys_days(curve->back().date);
    };
    if (curve == nullptr || curve->empty())
        throw discount_curve_required_error("curve_bootstrap_engine: pillar '" + pillar.point_id +
                                            "' needs the " + std::string(what) +
                                            " curve, and none was supplied");
    bool covered = covers(pillar.start_date) && covers(pillar.end_date);
    for (const auto& d : pillar.fixed_leg_dates)
        covered = covered && covers(d);
    if (!covered)
        throw discount_curve_required_error("curve_bootstrap_engine: the " + std::string(what) +
                                            " curve does not cover pillar '" + pillar.point_id +
                                            "'");
    return *curve;
}

}

double curve_bootstrap_engine::interpolate_discount_factor(
    const std::vector<bootstrapped_point>& points,
    std::chrono::year_month_day query_date,
    interpolation_method_code interpolation_method) {
    if (points.empty())
        throw std::invalid_argument("curve_bootstrap_engine: no points to interpolate from");
    if (!is_supported_interpolation_method(interpolation_method))
        throw std::invalid_argument(
            "curve_bootstrap_engine: unsupported interpolation_method '" +
            std::string(magic_enum::enum_name(interpolation_method)) +
            "' -- only LOG_LINEAR_DISCOUNT and FLAT_FORWARD_THEN_LOG_LINEAR are implemented");

    const auto qd = std::chrono::sys_days(query_date);
    if (qd < std::chrono::sys_days(points.front().date) ||
        qd > std::chrono::sys_days(points.back().date))
        throw std::out_of_range("curve_bootstrap_engine: query_date is outside the known "
                                "[first, last] point range -- cannot extrapolate");

    // Exact match (including the common case of querying the last-known point).
    for (const auto& p : points) {
        if (std::chrono::sys_days(p.date) == qd)
            return p.discount_factor;
    }

    // Bracket: the two known points either side of query_date. points is
    // ascending by date, so the first point whose date exceeds query_date
    // is the upper bracket.
    std::size_t hi_idx = 0;
    while (hi_idx < points.size() && std::chrono::sys_days(points[hi_idx].date) < qd)
        ++hi_idx;
    const auto& lo = points[hi_idx - 1];
    const auto& hi = points[hi_idx];

    // Both LOG_LINEAR_DISCOUNT and FLAT_FORWARD_THEN_LOG_LINEAR interpolate
    // the log of the discount factor linearly between two bootstrapped
    // points -- for a query strictly between two already-solved pillars,
    // flat-forward (constant instantaneous forward over the segment) and
    // log-linear-on-discount-factor are the same formula. The two labels
    // only diverge once a non-local method (e.g. a spline) exists for the
    // long end; see the class docs.
    const double t_total = interpolation_time_metric(lo.date, hi.date);
    const double t_query = interpolation_time_metric(lo.date, query_date);
    const double ln_lo = std::log(lo.discount_factor);
    const double ln_hi = std::log(hi.discount_factor);
    const double frac = t_total > 0.0 ? t_query / t_total : 0.0;
    return std::exp(ln_lo + frac * (ln_hi - ln_lo));
}

std::vector<bootstrapped_point>
curve_bootstrap_engine::bootstrap(std::chrono::year_month_day value_date,
                                  const std::vector<bootstrap_pillar>& pillars,
                                  day_count_convention_code day_count_convention,
                                  interpolation_method_code interpolation_method,
                                  const std::vector<bootstrapped_point>* discount_curve,
                                  const cross_currency_curves* cross_currency) {
    if (pillars.empty())
        throw std::invalid_argument("curve_bootstrap_engine: pillars must not be empty");
    if (!is_supported_interpolation_method(interpolation_method))
        throw std::invalid_argument(
            "curve_bootstrap_engine: unsupported interpolation_method '" +
            std::string(magic_enum::enum_name(interpolation_method)) +
            "' -- only LOG_LINEAR_DISCOUNT and FLAT_FORWARD_THEN_LOG_LINEAR are implemented");

    // Build-order check: when an external curve is supplied (bootstrapping
    // anything other than a self-contained FUNDING curve), it must already
    // cover every date this bootstrap run will need -- a stale or
    // incomplete external curve fails cleanly here rather than the caller
    // silently reading past its known range later.
    if (discount_curve) {
        if (discount_curve->empty())
            throw discount_curve_required_error(
                "curve_bootstrap_engine: discount_curve was supplied but is empty");
        auto covers = [&](std::chrono::year_month_day d) {
            const auto sd = std::chrono::sys_days(d);
            return sd >= std::chrono::sys_days(discount_curve->front().date) &&
                   sd <= std::chrono::sys_days(discount_curve->back().date);
        };
        for (const auto& p : pillars) {
            if (!covers(p.end_date) ||
                (p.curve_role != bootstrap_curve_role_code::DEPOSIT && !covers(p.start_date)))
                throw discount_curve_required_error(
                    "curve_bootstrap_engine: discount_curve does not cover pillar '" + p.point_id +
                    "' -- its required generation is stale or missing");
            for (const auto& d : p.fixed_leg_dates) {
                if (!covers(d))
                    throw discount_curve_required_error(
                        "curve_bootstrap_engine: discount_curve does not cover a fixed-leg date "
                        "for pillar '" +
                        p.point_id + "' -- its required generation is stale or missing");
            }
        }
    }

    std::vector<bootstrapped_point> curve_points;
    curve_points.push_back({"", value_date, 1.0});

    auto get_df = [&](std::chrono::year_month_day d) -> double {
        if (std::chrono::sys_days(d) == std::chrono::sys_days(curve_points.back().date))
            return curve_points.back().discount_factor;
        if (std::chrono::sys_days(d) > std::chrono::sys_days(curve_points.back().date))
            throw std::invalid_argument(
                "curve_bootstrap_engine: pillar depends on a date beyond what has been "
                "bootstrapped so far -- pillars must be supplied in strictly increasing "
                "maturity order");
        return interpolate_discount_factor(curve_points, d, interpolation_method);
    };

    std::vector<bootstrapped_point> result;
    result.reserve(pillars.size());

    for (const auto& p : pillars) {
        if (std::chrono::sys_days(p.end_date) <= std::chrono::sys_days(curve_points.back().date))
            throw std::invalid_argument("curve_bootstrap_engine: pillar '" + p.point_id +
                                        "' does not mature strictly after the previous pillar");

        double df_end;
        switch (p.curve_role) {
            case bootstrap_curve_role_code::DEPOSIT: {
                // curve_instrument_pricer::deposit_rate(df, yf) is documented as
                // P(0, tau) -- always anchored at the valuation date, df_start ==
                // 1.0 -- so a DEPOSIT pillar's start_date must be value_date
                // itself; anything else would silently discount from the wrong
                // base rather than failing loudly like every other check here.
                if (std::chrono::sys_days(p.start_date) != std::chrono::sys_days(value_date))
                    throw std::invalid_argument("curve_bootstrap_engine: DEPOSIT pillar '" +
                                                p.point_id +
                                                "' must have start_date == value_date");
                const double yf = day_count_calculator::year_fraction(
                    p.start_date, p.end_date, day_count_convention);
                // Inverts curve_instrument_pricer::deposit_rate(df, yf) = (1/df - 1)/yf.
                df_end = 1.0 / (1.0 + p.observed_rate * yf);
                break;
            }
            case bootstrap_curve_role_code::FRA: {
                const double yf = day_count_calculator::year_fraction(
                    p.start_date, p.end_date, day_count_convention);
                const double df_start = get_df(p.start_date);
                df_end = df_start / (1.0 + p.observed_rate * yf);
                break;
            }
            case bootstrap_curve_role_code::SWAP: {
                if (p.fixed_leg_dates.empty() || std::chrono::sys_days(p.fixed_leg_dates.back()) !=
                                                     std::chrono::sys_days(p.end_date))
                    throw std::invalid_argument(
                        "curve_bootstrap_engine: SWAP pillar '" + p.point_id +
                        "' must supply a non-empty fixed_leg_dates ending at its own end_date");

                const double df_start = get_df(p.start_date);

                // Every intermediate fixed-leg date must already be resolvable
                // from previously-bootstrapped points of the curve being solved.
                // A date beyond the current frontier would need a factor derived
                // from this very pillar's unsolved maturity, and the projection
                // curve cannot break that dependency, because it is the curve
                // being solved. The funding curve has no such restriction: it is
                // read, never solved.
                // A payment falling on the start date accrues nothing and
                // contributes nothing to either leg, so the ladder that follows
                // is the payment dates strictly after it.
                std::vector<std::chrono::year_month_day> payment_dates;
                std::vector<double> accruals;
                {
                    auto previous = p.start_date;
                    for (std::size_t i = 0; i < p.fixed_leg_dates.size(); ++i) {
                        const auto& d = p.fixed_leg_dates[i];
                        // The pillar's own maturity is the unknown being solved
                        // for and is expected to lie beyond the frontier; every
                        // earlier date is not, and cannot be derived from a
                        // factor this pillar has not produced yet.
                        const bool is_maturity = i + 1 == p.fixed_leg_dates.size();
                        if (!is_maturity && std::chrono::sys_days(d) >
                                                std::chrono::sys_days(curve_points.back().date))
                            throw std::invalid_argument(
                                "curve_bootstrap_engine: SWAP pillar '" + p.point_id +
                                "' has a fixed-leg date that falls strictly between the last "
                                "bootstrapped point and this pillar's own (still unknown) maturity "
                                "-- intermediate fixed-leg dates must align with the curve's own "
                                "tenor grid; resolving an unaligned intermediate date requires "
                                "iterative root-finding, not yet implemented");
                        const double accrual =
                            day_count_calculator::year_fraction(previous, d, day_count_convention);
                        previous = d;
                        if (accrual <= 0.0)
                            continue;
                        payment_dates.push_back(d);
                        accruals.push_back(accrual);
                    }
                }
                if (payment_dates.empty())
                    throw std::invalid_argument("curve_bootstrap_engine: SWAP pillar '" +
                                                p.point_id +
                                                "' has no accrual period after its start date");

                if (!discount_curve) {
                    // Self-discounting, so the floating leg telescopes and the
                    // par-rate identity solves in closed form:
                    //   S = (df_start - df_end) / (partial + last*df_end)
                    //   => df_end = (df_start - S*partial) / (1 + S*last)
                    double partial_annuity = 0.0;
                    for (std::size_t i = 0; i + 1 < payment_dates.size(); ++i)
                        partial_annuity += accruals[i] * get_df(payment_dates[i]);
                    const double last_accrual = accruals.back();
                    df_end = (df_start - p.observed_rate * partial_annuity) /
                             (1.0 + p.observed_rate * last_accrual);
                } else {
                    // Dual-curve: the forwards project off the curve being solved
                    // while the cash flows discount on the funding curve, so the
                    // floating leg no longer telescopes and the maturity factor
                    // has no closed form. The gap against the fixed leg falls
                    // monotonically as that factor rises, which makes bisection
                    // both safe and cheap.
                    std::vector<double> discount_factors;
                    discount_factors.reserve(payment_dates.size());
                    for (const auto& d : payment_dates)
                        discount_factors.push_back(
                            interpolate_discount_factor(*discount_curve, d, interpolation_method));

                    std::vector<double> known_projection;
                    known_projection.reserve(payment_dates.size());
                    for (std::size_t i = 0; i + 1 < payment_dates.size(); ++i)
                        known_projection.push_back(get_df(payment_dates[i]));

                    const double annuity =
                        curve_instrument_pricer::swap_fixed_leg_annuity(discount_factors, accruals);
                    auto gap = [&](double candidate) {
                        std::vector<double> projection;
                        projection.reserve(known_projection.size() + 2);
                        projection.push_back(df_start);
                        projection.insert(
                            projection.end(), known_projection.begin(), known_projection.end());
                        projection.push_back(candidate);
                        return curve_instrument_pricer::swap_floating_leg_present_value(
                                   projection, discount_factors) -
                               p.observed_rate * annuity;
                    };

                    // The root is normally below P(start), because a positive
                    // forward drives the factor down. A quote that implies a
                    // negative forward puts it above, which is legitimate, so the
                    // bracket expands until the gap changes sign rather than
                    // assuming the upper bound.
                    double lo = 1e-12;
                    double hi = df_start;
                    if (gap(lo) <= 0.0)
                        throw std::invalid_argument(
                            "curve_bootstrap_engine: SWAP pillar '" + p.point_id +
                            "' cannot be repriced against the supplied funding curve at any "
                            "positive maturity factor");
                    for (int expansion = 0; gap(hi) > 0.0 && expansion < 60; ++expansion)
                        hi *= 2.0;
                    if (gap(hi) > 0.0)
                        throw std::invalid_argument(
                            "curve_bootstrap_engine: SWAP pillar '" + p.point_id +
                            "' cannot be repriced against the supplied funding curve");
                    for (int iteration = 0; iteration < 200; ++iteration) {
                        const double mid = 0.5 * (lo + hi);
                        if (gap(mid) > 0.0)
                            lo = mid;
                        else
                            hi = mid;
                    }
                    df_end = 0.5 * (lo + hi);
                }
                break;
            }
            case bootstrap_curve_role_code::FX_FORWARD: {
                const auto& foreign =
                    read_cross_curve(cross_currency ? cross_currency->foreign_discount : nullptr,
                                     "foreign discount",
                                     p);
                if (cross_currency->fx_spot <= 0.0 || cross_currency->fx_points_scale <= 0.0)
                    throw std::invalid_argument("curve_bootstrap_engine: FX_FORWARD pillar '" +
                                                p.point_id +
                                                "' needs a positive spot and points scale");
                const double spot = cross_currency->fx_spot;
                const double forward = spot + p.observed_rate / cross_currency->fx_points_scale;
                if (forward <= 0.0)
                    throw std::invalid_argument("curve_bootstrap_engine: FX_FORWARD pillar '" +
                                                p.point_id +
                                                "' implies a forward at or below zero");
                const double foreign_start =
                    interpolate_discount_factor(foreign, p.start_date, interpolation_method);
                const double foreign_end =
                    interpolate_discount_factor(foreign, p.end_date, interpolation_method);
                const double ratio =
                    cross_currency->domestic_is_base ? forward / spot : spot / forward;
                df_end = get_df(p.start_date) * ratio * foreign_end / foreign_start;
                break;
            }
            case bootstrap_curve_role_code::XCCY_BASIS: {
                const auto& projection =
                    read_cross_curve(cross_currency ? cross_currency->domestic_projection : nullptr,
                                     "domestic projection",
                                     p);
                if (p.fixed_leg_dates.empty() || std::chrono::sys_days(p.fixed_leg_dates.back()) !=
                                                     std::chrono::sys_days(p.end_date))
                    throw std::invalid_argument(
                        "curve_bootstrap_engine: XCCY_BASIS pillar '" + p.point_id +
                        "' must supply a non-empty payment schedule ending at its own end_date");
                // With both notional exchanges the currency's leg is worth zero:
                //   -P(start) + sum_i (F_i + s) t_i P(d_i) + P(end) = 0
                // so the maturity factor solves in closed form once every
                // earlier payment date lies on the solved part of the curve.
                const double df_start = get_df(p.start_date);
                double earlier = 0.0;
                double last_coupon = 0.0;
                auto previous = p.start_date;
                for (std::size_t i = 0; i < p.fixed_leg_dates.size(); ++i) {
                    const auto& d = p.fixed_leg_dates[i];
                    const bool is_maturity = i + 1 == p.fixed_leg_dates.size();
                    if (!is_maturity &&
                        std::chrono::sys_days(d) > std::chrono::sys_days(curve_points.back().date))
                        throw std::invalid_argument(
                            "curve_bootstrap_engine: XCCY_BASIS pillar '" + p.point_id +
                            "' has a payment date between the last solved point and its own "
                            "maturity -- payment dates must align with the curve's tenor grid");
                    const double accrual =
                        day_count_calculator::year_fraction(previous, d, day_count_convention);
                    if (accrual <= 0.0) {
                        previous = d;
                        continue;
                    }
                    const double forward =
                        (interpolate_discount_factor(projection, previous, interpolation_method) /
                             interpolate_discount_factor(projection, d, interpolation_method) -
                         1.0) /
                        accrual;
                    const double coupon = (forward + p.observed_rate) * accrual;
                    previous = d;
                    if (is_maturity)
                        last_coupon = coupon;
                    else
                        earlier += coupon * get_df(d);
                }
                if (last_coupon == 0.0)
                    throw std::invalid_argument("curve_bootstrap_engine: XCCY_BASIS pillar '" +
                                                p.point_id +
                                                "' accrues nothing in its last period");
                df_end = (df_start - earlier) / (1.0 + last_coupon);
                if (df_end <= 0.0)
                    throw std::invalid_argument("curve_bootstrap_engine: XCCY_BASIS pillar '" +
                                                p.point_id +
                                                "' implies a maturity factor at or below zero");
                break;
            }
            default:
                throw std::invalid_argument(
                    "curve_bootstrap_engine: unrecognized bootstrap_curve_role_code");
        }

        curve_points.push_back({p.point_id, p.end_date, df_end});
        result.push_back({p.point_id, p.end_date, df_end});
    }

    return result;
}

}
