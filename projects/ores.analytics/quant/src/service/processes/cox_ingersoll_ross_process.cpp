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
#include "ores.analytics.quant/service/processes/cox_ingersoll_ross_process.hpp"
#include <cmath>
#include <stdexcept>
#include <utility>

namespace ores::analytics::quant::service {

cox_ingersoll_ross_process::cox_ingersoll_ross_process(const cox_ingersoll_ross_params& params,
                                                       math::rng_stream stream,
                                                       double dt)
    : cox_ingersoll_ross_process(params.kappa,
                                 params.theta,
                                 params.sigma,
                                 params.initial_rate,
                                 std::move(stream),
                                 dt,
                                 params.shift) {}

cox_ingersoll_ross_process::cox_ingersoll_ross_process(double kappa,
                                                       double theta,
                                                       double sigma,
                                                       double initial_rate,
                                                       math::rng_stream stream,
                                                       double dt,
                                                       double shift)
    : kappa_(kappa)
    , theta_(theta + shift)
    , sigma_(sigma)
    , rate_(initial_rate + shift)
    , dt_(dt)
    , shift_(shift)
    , rng_(std::move(stream)) {
    if (!(shift_ >= 0.0) || !std::isfinite(shift_))
        throw std::invalid_argument("cox_ingersoll_ross_process: shift must be non-negative");

    if (kappa_ <= 0.0)
        throw std::invalid_argument("cox_ingersoll_ross_process: kappa must be strictly positive");
    if (theta_ <= 0.0)
        throw std::invalid_argument(
            "cox_ingersoll_ross_process: theta plus the shift must be strictly positive");
    if (sigma_ < 0.0)
        throw std::invalid_argument("cox_ingersoll_ross_process: sigma must be non-negative");
    if (rate_ < 0.0)
        throw std::invalid_argument(
            "cox_ingersoll_ross_process: initial_rate must be at least minus the shift");
    if (dt_ <= 0.0)
        throw std::invalid_argument("cox_ingersoll_ross_process: dt must be strictly positive");
}

double cox_ingersoll_ross_process::next_stochastic() {
    const double decay = std::exp(-kappa_ * dt_);
    const double c = sigma_ * sigma_ * (1.0 - decay) / (4.0 * kappa_);
    const double d = 4.0 * kappa_ * theta_ / (sigma_ * sigma_);
    const double lambda = rate_ * decay / c;

    // std::poisson_distribution requires a strictly positive mean (asserts
    // in libstdc++); lambda == 0 (r_t == 0, the boundary CIR must be able
    // to reach) means N == 0 deterministically, so skip the draw rather
    // than constructing a distribution with mean 0.
    const int n = lambda > 0.0 ? std::poisson_distribution<int>(lambda / 2.0)(rng_) : 0;
    std::chi_squared_distribution<double> chi2(d + 2.0 * n);
    const double x = chi2(rng_);

    return c * x;
}

double cox_ingersoll_ross_process::next() {
    if (sigma_ == 0.0) {
        // Deterministic mean-reversion ODE: dr = kappa*(theta-r)*dt. The
        // general stochastic formulas above have a sigma-in-the-denominator
        // singularity at sigma == 0, so this is a genuinely separate branch,
        // not just an optimisation.
        rate_ = theta_ + (rate_ - theta_) * std::exp(-kappa_ * dt_);
        last_shock_ = 0.0;
    } else {
        // The exact step draws no normal, so its shock is the move standardised by the
        // transition's own mean and variance.
        const double decay = std::exp(-kappa_ * dt_);
        const double s2 = sigma_ * sigma_;
        const double mean = theta_ + (rate_ - theta_) * decay;
        const double variance = rate_ * s2 * decay * (1.0 - decay) / kappa_ +
                                theta_ * s2 * (1.0 - decay) * (1.0 - decay) / (2.0 * kappa_);
        rate_ = next_stochastic();
        last_shock_ = variance > 0.0 ? (rate_ - mean) / std::sqrt(variance) : 0.0;
    }
    return rate_ - shift_;
}

std::optional<double> cox_ingersoll_ross_process::last_shock() const {
    return last_shock_;
}

double cox_ingersoll_ross_process::current() const {
    return rate_ - shift_;
}

std::optional<domain::volatility_state> cox_ingersoll_ross_process::physical_volatility() const {
    const double s2 = sigma_ * sigma_;
    // The variance is linear in the shifted rate and moves with it, so the log of the variance
    // moves by sigma over the root of the rate, on the rate's own shock.
    const double volatility_of_variance = rate_ > 0.0 ? sigma_ / std::sqrt(rate_) : 0.0;
    return domain::volatility_state{.factors = {{{.variance = s2 * rate_,
                                                  .long_run_variance = s2 * theta_,
                                                  .reversion = kappa_,
                                                  .volatility_of_variance = volatility_of_variance,
                                                  .correlation = 1.0}}},
                                    .factor_count = 1,
                                    .backbone = 0.5,
                                    .level_reversion = kappa_};
}

double cox_ingersoll_ross_process::discount_factor(std::size_t ticks_ahead) const {
    // tau is real elapsed years, not a raw tick count -- see the class
    // docstring for why omitting the *dt_ scaling here silently
    // over-discounts by roughly 1/dt_ at fine tick granularities.
    const double tau = static_cast<double>(ticks_ahead) * dt_;
    if (sigma_ == 0.0) {
        // Exact deterministic path: P = exp(-integral of r(s) ds, 0..tau),
        // r(s) = theta + (r_0 - theta) * e^{-kappa*s}.
        const double integral =
            theta_ * tau + (rate_ - theta_) * (1.0 - std::exp(-kappa_ * tau)) / kappa_;
        return std::exp(-integral + shift_ * tau);
    }

    // Numerically stable form: the textbook formula divides through by
    // e^{gamma*tau}, which overflows to +inf for large tau (e.g. a
    // daily-tick 10Y+ tenor), collapsing b/a_base to inf/inf = NaN.
    // Dividing numerator and denominator by e^{gamma*tau} up front keeps
    // every exponent non-positive (gamma > kappa always, for sigma > 0),
    // so this is exact and overflow-free for any tau.
    const double gamma = std::sqrt(kappa_ * kappa_ + 2.0 * sigma_ * sigma_);
    const double e_neg_gamma_tau = std::exp(-gamma * tau);
    const double denom = (gamma + kappa_) * (1.0 - e_neg_gamma_tau) + 2.0 * gamma * e_neg_gamma_tau;
    const double b = 2.0 * (1.0 - e_neg_gamma_tau) / denom;
    const double a_base = (2.0 * gamma * std::exp(-(gamma - kappa_) * tau / 2.0)) / denom;
    const double exponent = 2.0 * kappa_ * theta_ / (sigma_ * sigma_);
    const double a = std::pow(a_base, exponent);
    return a * std::exp(-b * rate_ + shift_ * tau);
}

}
