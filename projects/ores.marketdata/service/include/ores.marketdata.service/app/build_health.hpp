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
 * FOR A PARTICULAR PURPOSE. See the GNU General Public License for more details.
 *
 * You should have received a copy of the GNU General Public License along with
 * this program; if not, write to the Free Software Foundation, Inc., 51 Franklin
 * Street, Fifth Floor, Boston, MA 02110-1301, USA.
 */
#ifndef ORES_MARKETDATA_SERVICE_APP_BUILD_HEALTH_HPP
#define ORES_MARKETDATA_SERVICE_APP_BUILD_HEALTH_HPP

#include "ores.analytics.quant/service/curve_bootstrap_engine.hpp"
#include "ores.analytics.quant/service/day_count_calculator.hpp"
#include "ores.marketdata.api/messaging/fx_vol_surface_operation_protocol.hpp"
#include "ores.marketdata.api/messaging/ir_vol_surface_operation_protocol.hpp"
#include "ores.marketdata.api/messaging/operations_protocol.hpp"
#include "ores.marketdata.service/export.hpp"
#include "ores.utility/codec/wire_fields.hpp"
#include <chrono>
#include <optional>
#include <span>
#include <string>
#include <string_view>
#include <type_traits>
#include <unordered_map>
#include <vector>

namespace ores::marketdata::service::app {

/**
 * @brief How far a person can trust one measure of a build, or the build.
 *
 * The order is the order of concern, so the worst of two grades is the greater.
 */
enum class health_grade { green, amber, red };

/**
 * @brief Which side of its limit a measure must stay on.
 */
enum class measure_sense { at_most, at_least };

/**
 * @brief One thing a build measures of itself.
 *
 * A measure is a number against a limit. The grade is stated with it and not
 * left to the reader, because what a breach means differs by measure: a fit
 * beyond its tolerance is a doubt, and an arbitrage is a fault.
 */
struct build_measure final {
    /// The stable name of the measure, such as fit_error_worst.
    std::string code;
    double value{};
    double limit{};
    measure_sense sense{measure_sense::at_most};
    /// What the value counts or is measured in, such as volatility or pillars.
    std::string unit;
    health_grade grade{health_grade::green};
    /// The points of the object the measure names, empty for a green measure.
    std::vector<std::string> where;

    friend bool operator==(const build_measure&, const build_measure&) = default;
};

/**
 * @brief The measures of one build, and the worst grade among them.
 */
struct build_health final {
    health_grade grade{health_grade::green};
    std::vector<build_measure> measures;

    friend bool operator==(const build_health&, const build_health&) = default;
};

/**
 * @brief The word a grade is stated with: green, amber or red.
 */
ORES_MARKETDATA_SERVICE_EXPORT std::string_view to_string(health_grade grade);

/**
 * @brief The health of an FX volatility surface, from what its calibration states.
 *
 * A pillar beyond the tolerance, a pillar no contributor quoted and a search
 * that did not converge are doubts, and grade amber. An arbitrage is a fault of
 * the surface and grades red: a butterfly and a calendar arbitrage each have a
 * measure, and a violation of any other kind is counted under a third, so no
 * violation is read as none.
 *
 * The worst error is graded against the tolerance, and the pillars within
 * tolerance are counted from the flag of each pillar. The caller states both
 * from one fit; where they disagree, the worst error names no pillar.
 *
 * @param converged Whether the search stopped within its tolerance.
 * @param max_abs_error The largest absolute error of a pillar, in volatility.
 * @param tolerance The error beyond which a pillar is flagged.
 */
ORES_MARKETDATA_SERVICE_EXPORT build_health
fx_vol_surface_health(bool converged,
                      double max_abs_error,
                      double tolerance,
                      std::span<const ores::marketdata::messaging::fx_vol_pillar_fit> pillars,
                      std::span<const ores::marketdata::messaging::fx_vol_violation> violations,
                      std::span<const ores::marketdata::messaging::fx_vol_missing_pillar> missing);

/**
 * @brief The health of an interest rate volatility surface, from what its
 * calibration states.
 *
 * A cell beyond the tolerance and a cell that lacks a strike level are doubts,
 * and grade amber. A violation is a fault of the surface, and grades red.
 *
 * @param max_cell_error The largest error of a cell, in volatility.
 * @param tolerance The error beyond which a cell is flagged.
 */
ORES_MARKETDATA_SERVICE_EXPORT build_health
ir_vol_surface_health(double max_cell_error,
                      double tolerance,
                      std::span<const ores::marketdata::messaging::ir_vol_cell_fit> cells,
                      std::span<const ores::marketdata::messaging::ir_vol_violation> violations,
                      std::span<const ores::marketdata::messaging::ir_vol_missing_cell> missing);

/**
 * @brief One observation of a spot: when it was observed, and its value.
 */
struct spot_tick final {
    std::chrono::system_clock::time_point at;
    double value{};
};

/**
 * @brief The limits a spot is graded against.
 *
 * The defaults are a first judgement and not a calibrated set.
 */
struct spot_health_limits final {
    /// The oldest latest observation a spot may have, in hours. The limit is
    /// longer than a weekend, when no market states a spot.
    double age_hours = 72.0;
    /// The observations the motion of a spot is read over.
    std::size_t motion_window = 20;
    /// The fewest observations that can show a spot did not move.
    std::size_t motion_fewest = 5;
    /// The newest observations a jump is looked for in.
    std::size_t jump_window = 5;
    /// The farthest an observation may be from the median, as a fraction of it.
    double jump = 0.05;
};

/**
 * @brief The health of a spot, from its newest observations.
 *
 * The observations are given newest first. A spot with none, and a latest
 * value that is not a positive number, are faults and grade red. The other
 * measures are doubts and grade amber: a latest observation that is old, a
 * spot whose newest observations all state one value, and a recent observation
 * far from the median of the observations given.
 *
 * The median is the reference of a jump because one wild observation does not
 * move it. The motion needs the fewest observations the limits state and the
 * jump needs three, and a measure that lacks them is left out. An observation
 * after the instant given has a negative age, which is within the limit. A
 * spot that trends by more than the limit across the observations given is
 * read as a jump.
 *
 * @param now The instant the age of the latest observation is measured at.
 */
ORES_MARKETDATA_SERVICE_EXPORT build_health spot_health(std::span<const spot_tick> newest_first,
                                                        std::chrono::system_clock::time_point now,
                                                        const spot_health_limits& limits = {});

/**
 * @brief What a build states of one pillar of a curve.
 *
 * A fact the build does not hold is left empty, and the measure that needs it
 * leaves the pillar out. A pillar that was asked and has no quote states no
 * rate, so only its tenor is read.
 */
struct curve_pillar final {
    std::string tenor;
    /// Whether an input was quoted for the pillar.
    bool quoted = true;
    /// The time from the reference date to the pillar, in years.
    double year_fraction{};
    double discount_factor{1.0};
    /// The continuously compounded zero rate, as a fraction.
    double zero_rate{};
    /// The rate the segment that ends at the pillar implies, as a fraction.
    double forward_rate{};
    /// The input instrument priced on the finished curve, less its quote.
    std::optional<double> repricing_error;
    /// The age of the pillar's input at the build, in hours.
    std::optional<double> input_age_hours;
    /// The zero rate of the build before this one.
    std::optional<double> prior_zero_rate;
    /// The standard deviation of the pillar's daily move over its history.
    std::optional<double> daily_volatility;
    /// Whether a jump of the forward into this pillar is expected, as at the
    /// turn of a year.
    bool expected_jump = false;

    friend bool operator==(const curve_pillar&, const curve_pillar&) = default;
};

/**
 * @brief The members of curve_pillar, as the record of a curve publish stores them.
 *
 * The names are the stored form of the pillars, so a change of one is a change
 * of what an older record reads as.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<curve_pillar>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"tenor", &curve_pillar::tenor},
        ::ores::utility::codec::field{"quoted", &curve_pillar::quoted},
        ::ores::utility::codec::field{"year_fraction", &curve_pillar::year_fraction},
        ::ores::utility::codec::field{"discount_factor", &curve_pillar::discount_factor},
        ::ores::utility::codec::field{"zero_rate", &curve_pillar::zero_rate},
        ::ores::utility::codec::field{"forward_rate", &curve_pillar::forward_rate},
        ::ores::utility::codec::field{"repricing_error", &curve_pillar::repricing_error},
        ::ores::utility::codec::field{"input_age_hours", &curve_pillar::input_age_hours},
        ::ores::utility::codec::field{"prior_zero_rate", &curve_pillar::prior_zero_rate},
        ::ores::utility::codec::field{"daily_volatility", &curve_pillar::daily_volatility},
        ::ores::utility::codec::field{"expected_jump", &curve_pillar::expected_jump},
    };
}

/**
 * @brief The limits a curve is graded against.
 *
 * The values are fractions of a rate unless they say otherwise. The defaults
 * are a first judgement and not a calibrated set.
 */
struct curve_health_limits final {
    /// The largest repricing error: a hundredth of a basis point.
    double repricing_tolerance = 1.0e-6;
    /// The lowest forward rate a market can state: negative rates are allowed.
    double forward_floor = -0.02;
    /// The largest change of the forward across one pillar.
    double forward_jump = 0.02;
    /// The oldest input a build may read, in hours.
    double input_age_hours = 36.0;
    /// The largest move of a pillar, in its own daily standard deviations.
    double move_sigmas = 4.0;
    /// The distance under which two rates are the same number.
    double same_rate = 1.0e-12;
};

/**
 * @brief The health of a curve, from what its build states of each pillar.
 *
 * A forward below the floor and a discount factor that is not positive are
 * faults of the curve, and grade red. A curve with no quoted pillar is no
 * curve, and grades red. A number that is not finite is read as a breach. The other measures are
 * doubts, and grade amber: an input that does not reprice, a forward that jumps, a pillar with no
 * quote, an old input, a wild move, a pillar that did not move, and a curve that is flat or a
 * straight line through its end pillars, which a market never states.
 *
 * A measure whose facts no pillar holds is left out, and never read as green:
 * the forward jump needs two quoted pillars and the shape needs three. An
 * input observed after the as-of has a negative age and is counted.
 */
ORES_MARKETDATA_SERVICE_EXPORT build_health curve_health(std::span<const curve_pillar> pillars,
                                                         const curve_health_limits& limits = {});

/**
 * @brief The pillar facts that the analytics of one curve state.
 *
 * A bootstrapped point and the market pillar of its tenor are one pillar. The
 * age of an input is the time from its observation to the as-of of the read.
 * The analytics state no repricing error and no volatility of a pillar, so the
 * measures that need them are left out of the health of the curve. They state
 * only the pillars that were built, so every pillar is quoted and a pillar
 * that was asked and has no quote is not known here.
 */
ORES_MARKETDATA_SERVICE_EXPORT std::vector<curve_pillar>
curve_pillars_of(const ores::marketdata::messaging::get_curve_analytics_response& analytics);

/**
 * @brief The pillars of a curve as its build states them.
 *
 * The points are the ones the bootstrap solved, in the order of the pillars.
 * The zero rate is continuously compounded from the start date, and the
 * forward is the rate of the segment that ends at the pillar. The age of an
 * input is the time from the instant its quote was observed at to the as-of of
 * the build, and is left out for a pillar whose instant is not known. A point
 * whose discount factor is not positive states no rate, and the forward of the
 * pillar after it is the rate from the last pillar that stated one.
 *
 * The build states no repricing error, no volatility of a pillar and no rate
 * of the set before, so the measures that need them are left out. Every point
 * the bootstrap solved had a quote, so every pillar is quoted.
 */
ORES_MARKETDATA_SERVICE_EXPORT std::vector<curve_pillar>
curve_pillars_of(std::span<const ores::analytics::quant::service::bootstrapped_point> points,
                 const std::unordered_map<std::string, std::chrono::system_clock::time_point>&
                     observed_at_by_point_id,
                 ores::analytics::quant::service::day_count_convention_code day_count,
                 std::chrono::year_month_day start,
                 std::chrono::system_clock::time_point as_of);

}

#endif
