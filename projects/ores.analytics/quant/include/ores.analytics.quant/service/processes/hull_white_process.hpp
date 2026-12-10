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
#ifndef ORES_ANALYTICS_QUANT_SERVICE_PROCESSES_HULL_WHITE_PROCESS_HPP
#define ORES_ANALYTICS_QUANT_SERVICE_PROCESSES_HULL_WHITE_PROCESS_HPP

#include "ores.analytics.quant/domain/i_yield_curve_process.hpp"
#include "ores.analytics.quant/export.hpp"
#include "ores.analytics.quant/math/rng_stream.hpp"
#include "ores.analytics.quant/service/processes/hull_white_params.hpp"
#include <cstdint>
#include <random>
#include <vector>

namespace ores::analytics::quant::service {

/**
 * @brief One-factor Hull-White short-rate process with a piecewise-constant,
 * time-varying mean-reversion level.
 *
 * dr = kappa * (theta(t) - r) * dt + sigma * dW
 *
 * Written in "target level" form -- kappa*(theta(t)-r), the same shape as
 * ornstein_uhlenbeck_process -- rather than Hull & White's original "drift intercept" form
 * (dr = [phi(t) - a*r]dt + sigma*dW, phi(t) = kappa*theta(t)); the two are
 * equivalent up to relabelling theta(t). This form is chosen deliberately:
 * it makes the degenerate kappa <= 0 case and the Vasicek special case
 * (theta(t) held constant) reduce to *exactly* ornstein_uhlenbeck_process's formula, not an
 * approximation of it.
 *
 * theta(t) is supplied as theta_path, a piecewise-constant function of
 * tick: theta at tick i is theta_path[i], or theta_path.back() for any
 * i >= theta_path.size() (the path is held flat once it runs out). A
 * single-element path makes this exactly the constant-theta (Vasicek)
 * case -- see vasicek_process, which composes this class that way rather
 * than duplicating its math.
 *
 * Fitting theta(t) to reproduce an observed market curve exactly (Hull &
 * White's original motivation) is out of scope here: that requires curve
 * bootstrapping, which this story deliberately does not build. theta_path
 * is a caller-supplied input; deriving a realistic one from real market
 * data is future work.
 *
 * dt is the year-fraction one tick represents (default 1.0 -- one tick per
 * year, i.e. this class's original, unscaled behaviour); kappa/theta/sigma
 * stay in their natural annualised units always -- callers never pre-scale
 * them for a finer tick granularity, they pass the real dt instead. See the
 * class's knowledge doc for the QuantLib cross-check this convention is
 * drawn from (speed and dt are always separate arguments there too, never a
 * pre-scaled composite).
 *
 * next() advances the short rate one tick using the *exact* one-step
 * Gaussian transition (not an Euler approximation) for that tick's local
 * theta:
 *   r_{i+1} = theta_i + (r_i - theta_i) * e^{-kappa*dt} +
 *             sigma * sqrt((1 - e^{-2*kappa*dt}) / (2*kappa)) * Z,  Z ~ N(0, 1)
 *
 * discount_factor() prices a zero-coupon bond off the *same* state and the
 * *same* per-tick transition law, via the standard backward recursion for
 * a discrete-time Gaussian affine short-rate model (Brigo & Mercurio,
 * "Interest Rate Models -- Theory and Practice", ch. 3): assuming
 * P_i = exp(A_i - B_i * r_i), matching moments of
 * P_i = exp(-r_i*dt) * E_i[P_{i+1}] gives, per tick (kappa > 0 case):
 *   B_i = dt + B_{i+1} * e^{-kappa*dt}
 *   A_i = A_{i+1} - B_{i+1} * theta_i * (1 - e^{-kappa*dt}) +
 *         0.5 * B_{i+1}^2 * sigma^2 * (1 - e^{-2*kappa*dt}) / (2*kappa)
 * with B_N = A_N = 0 at the bond's own maturity (tick N). This recursion
 * is exact and, by construction, consistent with next()'s simulation --
 * not a separate continuous-time approximation of it. The B_i accumulation
 * uses dt (not a flat 1) because each tick represents dt years of
 * bond-time, not a full year -- getting this wrong at a fine tick
 * granularity (e.g. dt=1/365) silently over-discounts by roughly a factor
 * of 1/dt over a multi-tick horizon.
 */
class ORES_ANALYTICS_QUANT_EXPORT hull_white_process final
    : public ores::analytics::quant::domain::i_yield_curve_process {
public:
    hull_white_process(double kappa,
                       std::vector<double> theta_path,
                       double sigma,
                       double initial_rate,
                       math::rng_stream stream,
                       double dt = 1.0);

    /**
     * @brief Construct from the strongly-typed parameter struct.
     *
     * The row-based parameter architecture (ores.synthetic) stores
     * parameters as {name, value} pairs; the mapping layer materialises
     * this struct from those rows and constructs the process through this
     * overload. The struct holds a single scalar theta, materialised here
     * as a one-element theta_path -- exactly the constant-theta (Vasicek)
     * case. Fitting a time-varying theta(t) to an observed market curve
     * remains out of scope of the row-based architecture.
     */
    explicit hull_white_process(const hull_white_params& params,
                                math::rng_stream stream,
                                double dt = 1.0);

    double next() override;
    double next_with_normal(double standard_normal) override;
    bool supports_external_normal() const override;
    double current() const override;
    /// A constant variance, sigma squared.
    std::optional<domain::volatility_state> physical_volatility() const override;
    std::optional<double> last_shock() const override;
    double discount_factor(std::size_t ticks_ahead) const override;

private:
    double theta_at(std::size_t tick) const;

    double kappa_;
    std::vector<double> theta_path_;
    double sigma_;
    double rate_;
    double dt_;
    std::size_t tick_ = 0;
    double last_shock_ = 0.0;
    math::rng_stream rng_;
    std::normal_distribution<double> normal_;
};

}

#endif
