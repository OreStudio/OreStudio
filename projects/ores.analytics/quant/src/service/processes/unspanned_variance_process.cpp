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
#include "ores.analytics.quant/service/processes/unspanned_variance_process.hpp"
#include <cmath>
#include <stdexcept>
#include <utility>

namespace ores::analytics::quant::service {

static_assert(domain::most_variance_factors >= 2,
              "the unspanned factor is stated beside the rate's own variance factor");

unspanned_variance_process::unspanned_variance_process(
    std::unique_ptr<domain::i_yield_curve_process> inner,
    const unspanned_variance_params& params,
    math::rng_stream stream,
    double dt)
    : inner_(std::move(inner))
    , params_(params)
    , rng_(stream) {
    if (!inner_)
        throw std::invalid_argument("unspanned_variance_process: no inner process");
    const auto state = inner_->physical_volatility();
    if (!state || state->factor_count != 1)
        throw std::invalid_argument(
            "unspanned_variance_process: the inner process must state one variance factor");
    if (!inner_->last_shock())
        throw std::invalid_argument(
            "unspanned_variance_process: the inner process must state its shock");
    if (!(params.reversion > 0.0 && std::isfinite(params.reversion)))
        throw std::invalid_argument(
            "unspanned_variance_process: the reversion must be positive and finite");
    if (!(params.volatility_of_variance >= 0.0 && std::isfinite(params.volatility_of_variance)))
        throw std::invalid_argument("unspanned_variance_process: the volatility of variance "
                                    "must be finite and not negative");
    if (!(params.correlation >= -1.0 && params.correlation <= 1.0))
        throw std::invalid_argument(
            "unspanned_variance_process: the correlation must lie in [-1, 1]");
    if (!(dt > 0.0 && std::isfinite(dt)))
        throw std::invalid_argument("unspanned_variance_process: dt must be positive and finite");

    const double k = params.reversion;
    const double xi = params.volatility_of_variance;
    decay_ = std::exp(-k * dt);
    spread_ = xi * std::sqrt(-std::expm1(-2.0 * k * dt) / (2.0 * k));
    mean_log_ = -xi * xi / (4.0 * k);
}

void unspanned_variance_process::step_factor() {
    const double rho = params_.correlation;
    const double own = normal_(rng_);
    const double z = rho * inner_->last_shock().value_or(0.0) + std::sqrt(1.0 - rho * rho) * own;
    log_multiplier_ = mean_log_ + (log_multiplier_ - mean_log_) * decay_ + spread_ * z;
}

double unspanned_variance_process::next() {
    const double rate = inner_->next();
    step_factor();
    return rate;
}

double unspanned_variance_process::next_with_normal(double standard_normal) {
    const double rate = inner_->next_with_normal(standard_normal);
    step_factor();
    return rate;
}

bool unspanned_variance_process::supports_external_normal() const {
    return inner_->supports_external_normal();
}

double unspanned_variance_process::max_step() const {
    return inner_->max_step();
}

double unspanned_variance_process::current() const {
    return inner_->current();
}

double unspanned_variance_process::discount_factor(std::size_t ticks_ahead) const {
    return inner_->discount_factor(ticks_ahead);
}

std::optional<double> unspanned_variance_process::last_shock() const {
    return inner_->last_shock();
}

double unspanned_variance_process::multiplier() const noexcept {
    return std::exp(log_multiplier_);
}

std::optional<domain::volatility_state> unspanned_variance_process::physical_volatility() const {
    auto state = inner_->physical_volatility();
    if (!state)
        return state;
    const auto& rate = state->factors[0];
    state->factors[1] = {.variance = rate.variance * (multiplier() - 1.0),
                         .long_run_variance = 0.0,
                         .reversion = params_.reversion,
                         .volatility_of_variance = params_.volatility_of_variance,
                         .correlation = params_.correlation};
    state->factor_count = 2;
    // The rate factor's shock is the rate's own when its correlation is one, as a square-root or
    // lognormal rate's is, and the unspanned shock is rho with the rate's, so the two correlate
    // by the product. A Gaussian rate's factor does not move, which makes the product unread.
    state->factor_correlation = rate.correlation * params_.correlation;
    return state;
}

}
