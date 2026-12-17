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
 * this program; if not, write to the Free Software Foundation, Inc., 51
 * Franklin Street, Fifth Floor, Boston, MA 02110-1301, USA.
 *
 */
#include "ores.analytics.quant/service/processes/gjr_garch_variance_process.hpp"
#include "ores.analytics.quant/math/return_moments.hpp"
#include <algorithm>
#include <cmath>
#include <stdexcept>
#include <string>
#include <utility>

namespace ores::analytics::quant::service {

namespace {

/// Two tick counts this close are one: the day's ticks accumulate by addition.
constexpr double tick_tolerance = 1e-9;

bool positive_finite(double v) {
    return v > 0.0 && std::isfinite(v);
}

}

gjr_garch_variance_process::gjr_garch_variance_process(
    std::unique_ptr<domain::i_stochastic_process> inner,
    math::gjr_garch_model model,
    daily_variance_frame frame,
    double initial_daily_variance,
    std::optional<double> initial_daily_level)
    : inner_(std::move(inner))
    , model_(model)
    , frame_(frame)
    , state_{.variance = initial_daily_variance,
             .level = initial_daily_level.value_or(model.long_run_variance())} {
    if (!inner_)
        throw std::invalid_argument("gjr_garch_variance_process: the inner process is null");
    if (!inner_->supports_volatility_multiplier())
        throw std::invalid_argument(
            "gjr_garch_variance_process: the inner process cannot scale its volatility");
    if (!positive_finite(frame_.ticks_per_day))
        throw std::invalid_argument(
            "gjr_garch_variance_process: ticks_per_day must be positive and finite");
    if (!positive_finite(frame_.inner_daily_variance))
        throw std::invalid_argument(
            "gjr_garch_variance_process: the inner daily variance must be positive and finite");
    if (!std::isfinite(frame_.inner_daily_drift))
        throw std::invalid_argument(
            "gjr_garch_variance_process: the inner daily drift must be finite");
    if (!positive_finite(state_.level))
        throw std::invalid_argument(
            "gjr_garch_variance_process: the initial level must be positive and finite");
    if (!positive_finite(state_.variance))
        throw std::invalid_argument(
            "gjr_garch_variance_process: the initial daily variance must be positive and finite");
    inner_->set_volatility_multiplier(std::sqrt(state_.variance / frame_.inner_daily_variance));
    day_open_ = inner_->current();
}

double gjr_garch_variance_process::next() {
    return next(1.0);
}

double gjr_garch_variance_process::next(double elapsed_ticks) {
    if (!(elapsed_ticks > 0.0))
        throw std::invalid_argument(
            "gjr_garch_variance_process: elapsed_ticks must be strictly positive");
    double left = elapsed_ticks;
    while (left > tick_tolerance) {
        const double segment = std::min(left, frame_.ticks_per_day - ticks_into_day_);
        inner_->next(segment);
        ticks_into_day_ += segment;
        left -= segment;
        if (ticks_into_day_ >= frame_.ticks_per_day - tick_tolerance)
            roll();
    }
    return inner_->current();
}

void gjr_garch_variance_process::roll() {
    const double close = inner_->current();
    const double day_return = frame_.measure == return_measure::log_return ?
                                  std::log(close / day_open_) :
                                  close - day_open_;
    if (!std::isfinite(day_return))
        throw std::runtime_error("gjr_garch_variance_process: the day's return is not finite; "
                                 "the inner process closed the day at " +
                                 std::to_string(close) + " from " + std::to_string(day_open_));
    // The inner law's own daily mean is removed, as a fit removes its sample's mean, so
    // the recursion reacts to the surprise and not to the drift.
    state_ = model_.next(state_, day_return - frame_.inner_daily_drift);
    inner_->set_volatility_multiplier(std::sqrt(state_.variance / frame_.inner_daily_variance));
    ticks_into_day_ = 0.0;
    day_open_ = close;
}

double gjr_garch_variance_process::next_with_normal(double standard_normal) {
    // The inner law's dispersion already carries the day's variance, so the market's
    // normal passes through unchanged. One normal is one tick, because the inner
    // process draws its component per tick; a tick that crosses the end of the day
    // belongs to the day it completes, since one normal cannot be split there.
    static_cast<void>(inner_->next_with_normal(standard_normal));
    ticks_into_day_ += 1.0;
    if (ticks_into_day_ >= frame_.ticks_per_day - tick_tolerance)
        roll();
    return inner_->current();
}

bool gjr_garch_variance_process::supports_external_normal() const {
    return inner_->supports_external_normal();
}

bool gjr_garch_variance_process::supports_variable_step() const {
    return inner_->supports_variable_step();
}

void gjr_garch_variance_process::set_tail_tilt(double tilt) {
    inner_->set_tail_tilt(tilt);
}

double gjr_garch_variance_process::max_step() const {
    return inner_->max_step();
}

double gjr_garch_variance_process::current() const {
    return inner_->current();
}

std::optional<domain::volatility_state> gjr_garch_variance_process::physical_volatility() const {
    constexpr double days = domain::volatility_days_per_year;
    const double root_days = std::sqrt(days);
    // A persistence of zero forgets the day's variance at the next close, so the state is the
    // long-run level from then on.
    const auto reversion = [&](double persistence) {
        return persistence > 0.0 ? -std::log(persistence) * days : 0.0;
    };
    domain::volatility_state state{.backbone = 1.0,
                                   .skewness = frame_.inner_daily_shape.skewness,
                                   .excess_kurtosis =
                                       std::min(frame_.inner_daily_shape.excess_kurtosis,
                                                math::gram_charlier_most_excess_kurtosis)};
    const auto& long_run = model_.long_run();
    if (!long_run) {
        const auto motion = math::variance_motion(model_, frame_.inner_daily_shape);
        state.factors[0] = {.variance = state_.variance * days,
                            .long_run_variance = model_.long_run_variance() * days,
                            .reversion = reversion(model_.persistence()),
                            .volatility_of_variance = motion.volatility_of_variance * root_days,
                            .correlation = motion.correlation};
        state.factor_count = 1;
        return state;
    }
    const auto motion = math::component_motion(model_, frame_.inner_daily_shape);
    state.factors[0] = {.variance = state_.level * days,
                        .long_run_variance = model_.long_run_variance() * days,
                        .reversion = reversion(long_run->persistence),
                        .volatility_of_variance =
                            motion.long_run.volatility_of_variance * root_days,
                        .correlation = motion.long_run.correlation};
    state.factors[1] = {.variance = (state_.variance - state_.level) * days,
                        .long_run_variance = 0.0,
                        .reversion = reversion(model_.persistence()),
                        .volatility_of_variance =
                            motion.short_run.volatility_of_variance * root_days,
                        .correlation = motion.short_run.correlation};
    state.factor_count = 2;
    state.factor_correlation = motion.correlation;
    return state;
}

}
