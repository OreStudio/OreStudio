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
#ifndef ORES_ANALYTICS_QUANT_SERVICE_PROCESSES_COX_INGERSOLL_ROSS_PROCESS_HPP
#define ORES_ANALYTICS_QUANT_SERVICE_PROCESSES_COX_INGERSOLL_ROSS_PROCESS_HPP

#include "ores.analytics.quant/domain/i_yield_curve_process.hpp"
#include "ores.analytics.quant/export.hpp"
#include "ores.analytics.quant/math/rng_stream.hpp"
#include "ores.analytics.quant/service/processes/cox_ingersoll_ross_params.hpp"
#include <cstdint>
#include <random>

namespace ores::analytics::quant::service {

/**
 * @brief Cox-Ingersoll-Ross (1985) mean-reverting, non-negative short-rate
 * process.
 *
 * dr = kappa * (theta - r) * dt + sigma * sqrt(r) * dW
 *
 * Unlike Vasicek/Hull-White (Gaussian, dr driven by dW alone), CIR's
 * sqrt(r) volatility term keeps r non-negative (strictly positive if the
 * Feller condition 2*kappa*theta >= sigma^2 holds; otherwise r can touch
 * zero but not go negative) and gives r_{t+1} | r_t a non-central
 * chi-squared distribution rather than a Gaussian one -- there is no
 * Euler-discretisation approximation here: next() draws the *exact*
 * transition via the standard Poisson-mixture-of-central-chi-squared
 * construction (Glasserman, "Monte Carlo Methods in Financial
 * Engineering", 2003, section 3.4):
 *
 *   c = sigma^2 * (1 - e^{-kappa}) / (4 * kappa)
 *   d = 4 * kappa * theta / sigma^2               (degrees of freedom)
 *   lambda = r_t * e^{-kappa} / c                  (non-centrality)
 *   N ~ Poisson(lambda / 2)
 *   r_{t+1} = c * X,  X ~ chi-squared(d + 2*N)
 *
 * kappa must be strictly positive (the sqrt(r) volatility term makes
 * kappa <= 0 ill-posed -- c above divides by kappa), unlike Vasicek/
 * Hull-White, which tolerate kappa <= 0 as a degenerate driftless case.
 * sigma == 0 is handled separately as the deterministic mean-reversion
 * ODE (dr = kappa*(theta-r)*dt), since the general formulas above and the
 * closed-form bond price both have a sigma-in-the-denominator singularity
 * at sigma == 0.
 *
 * dt is the year-fraction one tick represents (default 1.0); kappa/theta/
 * sigma stay in their natural annualised units always. decay/c/lambda in
 * the transition above use e^{-kappa*dt} in place of e^{-kappa}.
 *
 * discount_factor() uses the standard CIR closed-form affine bond price
 * (Cox, Ingersoll & Ross, 1985, "A Theory of the Term Structure of
 * Interest Rates", Econometrica 53(2)):
 *   gamma = sqrt(kappa^2 + 2*sigma^2)
 *   B(tau) = 2*(e^{gamma*tau} - 1) / ((gamma+kappa)*(e^{gamma*tau}-1) + 2*gamma)
 *   A(tau) = [2*gamma*e^{(kappa+gamma)*tau/2} /
 *             ((gamma+kappa)*(e^{gamma*tau}-1) + 2*gamma)] ^ (2*kappa*theta/sigma^2)
 *   P(tau) = A(tau) * e^{-B(tau)*r_t},  tau = ticks_ahead * dt
 * tau is scaled by dt because it represents real elapsed years, not a raw
 * tick count -- see the class's knowledge doc for why omitting this
 * silently over-discounts by roughly 1/dt at fine tick granularities.
 */
class ORES_ANALYTICS_QUANT_EXPORT cox_ingersoll_ross_process final
    : public ores::analytics::quant::domain::i_yield_curve_process {
public:
    cox_ingersoll_ross_process(double kappa,
                               double theta,
                               double sigma,
                               double initial_rate,
                               math::rng_stream stream,
                               double dt = 1.0,
                               double shift = 0.0);

    /**
     * @brief Construct from the strongly-typed parameter struct.
     *
     * The row-based parameter architecture (ores.synthetic) stores
     * parameters as {name, value} pairs; the mapping layer materialises
     * this struct from those rows and constructs the process through this
     * overload.
     */
    explicit cox_ingersoll_ross_process(const cox_ingersoll_ross_params& params,
                                        math::rng_stream stream,
                                        double dt = 1.0);

    double next() override;
    double current() const override;
    /// sigma squared times the shifted rate, reverting with the rate to sigma squared
    /// times the shifted theta.
    std::optional<domain::volatility_state> physical_volatility() const override;
    std::optional<double> last_shock() const override;
    double discount_factor(std::size_t ticks_ahead) const override;

private:
    double kappa_;
    /// The long-run level of r + shift, which is what the square root runs on.
    double theta_;
    double sigma_;
    /// r + shift: the state the CIR dynamics evolve.
    double rate_;
    double last_shock_ = 0.0;
    double dt_;
    double shift_;
    math::rng_stream rng_;

    /// True Feller-consistent step (sigma > 0); sigma == 0 uses the
    /// deterministic ODE path instead via next().
    double next_stochastic();
};

}

#endif
