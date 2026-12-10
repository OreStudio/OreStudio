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
#ifndef ORES_ANALYTICS_QUANT_SERVICE_PROCESS_FACTORY_HPP
#define ORES_ANALYTICS_QUANT_SERVICE_PROCESS_FACTORY_HPP

#include "ores.analytics.quant/domain/i_stochastic_process.hpp"
#include "ores.analytics.quant/domain/i_yield_curve_process.hpp"
#include "ores.analytics.quant/export.hpp"
#include "ores.analytics.quant/math/gjr_garch.hpp"
#include "ores.analytics.quant/math/rng_stream.hpp"
#include <cstdint>
#include <memory>
#include <optional>
#include <string>
#include <vector>

namespace ores::analytics::quant::service {

/**
 * @brief Factory for i_stochastic_process implementations.
 *
 * Kept minimal at the scaffold stage; will grow as more process types
 * are added in later implementation steps.
 */
class ORES_ANALYTICS_QUANT_EXPORT process_factory {
public:
    /**
     * @brief Build the price process for the given engine.
     *
     * @param process_type "geometric" (GBM), "arithmetic" (additive), or "ornstein_uhlenbeck"
     *        (Ornstein-Uhlenbeck, mean-reverting). Any unrecognised value
     *        falls back to geometric.
     *
     * For "ornstein_uhlenbeck" the GMM component channels are repurposed as scalar
     * parameters rather than a mixture (OU is a single-regime process, not a
     * mixture): weights[0] = kappa (reversion speed), stdevs[0] = sigma
     * (volatility), and initial_price doubles as theta (long-run mean) — the
     * process reverts toward its own starting level by default. means is
     * unused for "ornstein_uhlenbeck".
     *
     * @param dt The year-fraction one tick represents, forwarded to "ornstein_uhlenbeck"
     *        only (default 1.0 -- one tick per year); "geometric"/
     *        "arithmetic" take means/stdevs as already-per-tick log-return
     *        moments with no kappa/dt coupling, so dt does not apply to
     *        them.
     */
    static std::unique_ptr<ores::analytics::quant::domain::i_stochastic_process>
    make_process(const std::string& process_type,
                 std::vector<double> means,
                 std::vector<double> stdevs,
                 std::vector<double> weights,
                 double initial_price,
                 math::rng_stream stream,
                 double dt = 1.0);

    /**
     * @brief Build a mixture price process whose daily variance follows a GJR-GARCH(1,1).
     *
     * The mixture is built as make_process() builds it and wrapped in a
     * gjr_garch_variance_process. The mixture's own daily variance is the GARCH
     * long-run variance, so the volatility a feed is calibrated to is the level the
     * GARCH variance reverts to, and p_minus is the mixture's own.
     *
     * @param process_type "geometric" or "arithmetic"; any other engine cannot scale
     *        its law and is refused.
     * @param ticks_per_day Nominal ticks in a market day.
     * @param initial_variance_ratio The first day's variance over the long-run level.
     * @param long_run The long-run component of a component GARCH; none for a GJR-GARCH(1,1).
     * @param initial_level_ratio The first day's long-run level over the long-run variance.
     *        It must be positive and finite.
     * @throws std::invalid_argument for an engine that cannot scale, parameters
     *         make_process() refuses, or a shape outside the admissible region.
     */
    static std::unique_ptr<ores::analytics::quant::domain::i_stochastic_process>
    make_gjr_garch_process(const std::string& process_type,
                           std::vector<double> means,
                           std::vector<double> stdevs,
                           std::vector<double> weights,
                           double initial_price,
                           math::rng_stream stream,
                           const math::gjr_garch_shape& shape,
                           double ticks_per_day,
                           double initial_variance_ratio = 1.0,
                           std::optional<math::long_run_component> long_run = std::nullopt,
                           double initial_level_ratio = 1.0);

    /**
     * @brief Build a short-rate process that also exposes the model's
     * implied zero-coupon bond price (the "latent curve").
     *
     * @param process_type "vasicek", "cox_ingersoll_ross", or "hull_white". Any other
     *        value throws std::invalid_argument -- unlike make_process()
     *        above, there is no silent fallback, since a caller asking
     *        for a yield-curve process by an unrecognised name almost
     *        certainly has a bug, not a reasonable default to fall back
     *        to.
     * @param theta_path The mean-reversion level (constant for "vasicek"/
     *        "cox_ingersoll_ross" -- only theta_path.front() is used; piecewise-constant
     *        per tick for "hull_white", see hull_white_process).
     * @param dt The year-fraction one tick represents (default 1.0 -- one
     *        tick per year). kappa/theta_path/sigma/initial_rate stay in
     *        their natural annualised units regardless of dt; callers never
     *        pre-scale them for a finer tick granularity (e.g. daily ticks
     *        use dt=1.0/365.0, not a pre-divided kappa) -- see
     *        hull_white_process's docstring for why.
     */
    static std::unique_ptr<ores::analytics::quant::domain::i_yield_curve_process>
    make_yield_curve_process(const std::string& process_type,
                             double kappa,
                             std::vector<double> theta_path,
                             double sigma,
                             double initial_rate,
                             math::rng_stream stream,
                             double dt = 1.0,
                             double shift = 0.0);
};

}

#endif
