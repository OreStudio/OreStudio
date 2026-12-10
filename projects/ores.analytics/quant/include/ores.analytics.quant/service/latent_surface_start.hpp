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
#ifndef ORES_ANALYTICS_QUANT_SERVICE_LATENT_SURFACE_START_HPP
#define ORES_ANALYTICS_QUANT_SERVICE_LATENT_SURFACE_START_HPP

#include "ores.analytics.quant/domain/volatility_state.hpp"
#include "ores.analytics.quant/export.hpp"
#include "ores.analytics.quant/math/ir_vol_derivation.hpp"
#include "ores.analytics.quant/service/ssvi_calibration_engine.hpp"
#include <expected>
#include <span>
#include <string>

namespace ores::analytics::quant::service {

/// An expiry a latent surface quotes.
struct latent_surface_expiry final {
    std::string expiry_id;
    double years = 0.0;
};

/// How a day's shape is carried to an expiry.
struct latent_surface_start_settings final {
    double days_per_year = domain::volatility_days_per_year;
    /// How fast a day's shape fades over an expiry, as the derived FX quotes read it: one for
    /// independent days, less for days whose variance clusters.
    double shape_decay = 0.85;
};

/**
 * @brief The mean annual variance a state forecasts over the next @p years: the sum of its
 * factors' forecasts.
 *
 * A factor reverting at speed k from v0 to L has the mean L + (v0 - L)(1 - e^(-kT)) / (kT)
 * over [0, T]: the term structure of a GARCH(1,1) variance forecast, with k the log of one over
 * the persistence per day (Hull, Options, Futures, and Other Derivatives, the chapter on
 * volatility), and the mean of a Cox-Ingersoll-Ross variance alike. With no reversion it is v0.
 */
[[nodiscard]] ORES_ANALYTICS_QUANT_EXPORT double
forecast_variance(const domain::volatility_state& state, double years) noexcept;

/**
 * @brief The SSVI surface a latent surface starts at: where its underlying's law puts it.
 *
 * Each expiry's ATM total variance is the variance the state forecasts to it, times its years.
 * The skew and the curvature come from the shape of a return over each expiry, a day's shape
 * carried by over_days and held in the Gram-Charlier region. The Gram-Charlier smile of Backus,
 * Foresi, Li and Wu (1997) has an ATM slope s / (6 sqrt T) and curvature k / (12 sigma T) in
 * log-moneyness, for a skewness s and an excess kurtosis k; an SSVI slice with gamma one half
 * has rho eta / (2 sqrt T) and eta^2 (1 - 2 rho^2) / (4 sigma T). So rho eta = s / 3 and
 * eta^2 = k / 3 + 2 (s / 3)^2 match the two at an expiry. SSVI holds one rho and one eta for
 * every expiry while the shape fades with the expiry, so the surface takes the mean of each
 * expiry's s / 3 and k / 3. Eta is held in [0.01, 1.4] and rho in [-0.99, 0.99], inside the
 * bounds the generator keeps them in. With gamma one half the butterfly condition
 * theta phi^2 (1 + |rho|) <= 4 of Gatheral and Jacquier (2014) reads eta^2 (1 + |rho|) <= 4,
 * which those bounds keep at 3.9 at most. Their other condition, theta phi (1 + |rho|) < 4, reads
 * eta sqrt(theta) (1 + |rho|) < 4 and binds at a long, volatile expiry, so eta is also held below
 * 4 / (1.99 sqrt(theta)) at the longest expiry.
 *
 * Refuses a state with no factor or more than it can carry, a factor whose variance is not
 * finite, whose long-run variance, reversion or volatility of variance is negative or not
 * finite, whose variance is below zero without reverting, or whose correlation lies outside
 * [-1, 1], a factor correlation outside [-1, 1], a total variance that is not positive, a
 * backbone outside [0, 1], no expiry, expiries that do not rise strictly in years, and an expiry
 * the state forecasts no positive variance to, which factors reverting at different speeds can
 * give.
 */
[[nodiscard]] ORES_ANALYTICS_QUANT_EXPORT std::expected<ssvi_parameters, std::string>
start_from_law(const domain::volatility_state& state,
               std::span<const latent_surface_expiry> expiries,
               const latent_surface_start_settings& settings = {});

/**
 * @brief The ATM normal volatility of a swaption pillar, where its short rate's law puts it.
 *
 * The root of the short rate's variance forecast to the expiry, times the Gaussian projection
 * factor of =projection_factor= at the state's level reversion: the same model the derived
 * interest rate source projects through, so the latent surface and the derived quotes read one
 * law. The Gaussian factor stands for every short rate; for a square-root rate it is the
 * approximation =projection_factor= states, off most at a long tenor with little reversion.
 *
 * Refuses what =forecast_variance= and =projection_factor= refuse: a variance that is not positive
 * and finite, a negative reversion, and a pillar that is not positive.
 */
[[nodiscard]] ORES_ANALYTICS_QUANT_EXPORT std::expected<double, std::string>
swaption_atm_normal_volatility(const domain::volatility_state& state, math::swaption_pillar pillar);

/**
 * @brief The surface one swap tenor of a latent swaption surface starts at.
 *
 * Each expiry's ATM total variance is the pillar's ATM normal volatility squared times its years,
 * a normal total variance on the generator's scale. A Gaussian short rate has no skew, so the
 * smile starts flat: rho zero and eta at its floor.
 *
 * Refuses what swaption_atm_normal_volatility refuses, no expiry, and expiries that do not rise
 * strictly in years.
 */
[[nodiscard]] ORES_ANALYTICS_QUANT_EXPORT std::expected<ssvi_parameters, std::string>
start_swaption_tenor(const domain::volatility_state& state,
                     std::span<const latent_surface_expiry> expiries,
                     double term_years);

}

#endif
