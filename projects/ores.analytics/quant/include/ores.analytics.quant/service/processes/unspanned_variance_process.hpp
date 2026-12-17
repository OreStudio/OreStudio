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
#ifndef ORES_ANALYTICS_QUANT_SERVICE_PROCESSES_UNSPANNED_VARIANCE_PROCESS_HPP
#define ORES_ANALYTICS_QUANT_SERVICE_PROCESSES_UNSPANNED_VARIANCE_PROCESS_HPP

#include "ores.analytics.quant/domain/i_yield_curve_process.hpp"
#include "ores.analytics.quant/export.hpp"
#include "ores.analytics.quant/math/rng_stream.hpp"
#include <memory>
#include <optional>
#include <random>

namespace ores::analytics::quant::service {

/// How a short rate's unspanned variance moves, all annualised.
struct unspanned_variance_params final {
    /// The speed the variance returns to the rate's own, per year; above zero.
    double reversion = 0.0;
    /// The volatility of the variance's relative change, per root year; not negative.
    double volatility_of_variance = 0.0;
    /// The correlation of the variance's shock with the rate's, in [-1, 1].
    double correlation = 0.0;
};

/**
 * @brief A short-rate process with a variance factor that bond prices do not span.
 *
 * The rate, its curve and its discount factors are the inner process's, untouched: the factor
 * draws from a stream of its own and reads the rate's standardised shock, so a run with the
 * factor publishes the same curve as a run without it. The factor scales the variance the rate
 * states to a surface by m, whose logarithm reverts at the given speed to the level that makes
 * the stationary mean of m one,
 *
 *   ln m' = mu + (ln m - mu) e^(-k dt) + xi sqrt((1 - e^(-2 k dt)) / (2 k)) z,
 *   mu = -xi^2 / (4 k),  z = rho z_rate + sqrt(1 - rho^2) z_own,
 *
 * so m moves by xi relative to itself, correlated rho with the rate, and the variance a surface
 * reads reverts to the rate's own. Collin-Dufresne and Goldstein (2002) name such a factor
 * unspanned: it moves option prices and no bond price.
 *
 * The factor steps from its own stream whether the rate draws its normal or is handed one, so a
 * normal shared across series to correlate their rates leaves their unspanned factors
 * uncorrelated with each other. A Cox-Ingersoll-Ross rate's shock is its exact move
 * standardised, which is skewed, so the factor's correlation with it holds to the second moment
 * only.
 *
 * The state is the inner process's, with one factor more: the deviation V (m - 1) from the
 * rate's variance V, reverting to zero at k, moving by xi over the whole variance, correlated
 * rho with the rate. The inner state's own factor is kept, and the two factors' shocks
 * correlate by the inner factor's correlation times rho.
 */
class ORES_ANALYTICS_QUANT_EXPORT unspanned_variance_process final
    : public domain::i_yield_curve_process {
public:
    /**
     * @param inner The short-rate process, which states one variance factor and its shock.
     * @param params How the factor moves.
     * @param stream The factor's own draws, apart from the rate's.
     * @param dt The years one tick of the inner process stands for.
     * @throws std::invalid_argument when the inner process states no single-factor state or no
     *         shock, or a parameter lies outside its range.
     */
    unspanned_variance_process(std::unique_ptr<domain::i_yield_curve_process> inner,
                               const unspanned_variance_params& params,
                               math::rng_stream stream,
                               double dt);

    double next() override;
    double next_with_normal(double standard_normal) override;
    bool supports_external_normal() const override;
    double max_step() const override;
    double current() const override;
    std::optional<domain::volatility_state> physical_volatility() const override;
    double discount_factor(std::size_t ticks_ahead) const override;
    std::optional<double> last_shock() const override;

    /// The factor now: the variance a surface reads over the rate's own.
    [[nodiscard]] double multiplier() const noexcept;

private:
    void step_factor();

    std::unique_ptr<domain::i_yield_curve_process> inner_;
    unspanned_variance_params params_;
    math::rng_stream rng_;
    std::normal_distribution<double> normal_;
    double decay_;
    double spread_;
    double mean_log_;
    double log_multiplier_ = 0.0;
};

}

#endif
