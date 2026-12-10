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
};

/**
 * @brief The smile a law gives at one expiry, at the money.
 *
 * The implied volatility at the log-moneyness k = ln(K / F) is sqrt(atm_variance) + skew k +
 * curvature k^2 near the money. The ATM variance is annual.
 */
struct law_smile final {
    double atm_variance = 0.0;
    double skew = 0.0;
    double curvature = 0.0;
};

/**
 * @brief One slice of an eSSVI surface (Hendriks and Martini 2019): its ATM total variance
 * theta, its skew rho and its curvature psi = theta phi(theta).
 */
struct essvi_slice final {
    double theta = 0.0;
    double rho = 0.0;
    double psi = 0.0;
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
 * @brief The smile an underlying's law gives at an expiry @p years away.
 *
 * The ATM variance is the state's forecast to the expiry. The skew and the curvature are the
 * forward variance expansion of Bergomi and Guyon (2012) at second order in the volatility of
 * variance, plus the Gram-Charlier smile of the independent part (Backus, Foresi, Li and Wu
 * 1997).
 *
 * The expansion reads each factor i as moving its forward variances by
 * e^(-k_i (u - t)) w_i V dW_i, with V the underlying's variance, w_i its volatility of variance
 * and dW_i correlated rho_i with the underlying and with the other factor as the state says.
 * Along the forward curve xi(t) the state forecasts, with A(t) = sum_i rho_i w_i G_i(t) and
 * G_i(t) = (1 - e^(-k_i (T - t))) / k_i:
 *
 * - C^{x xi} = int_0^T xi(t)^{3/2} A(t) dt, the covariance of the log spot with the forward
 *   variances;
 * - C^{xi xi} = int_0^T xi(t)^2 sum_ij rho_ij w_i w_j G_i(t) G_j(t) dt, theirs with one another;
 * - C^mu = int_0^T (3/2) xi(u)^{1/2} A(u) int_0^u xi(t)^{3/2} sum_j rho_j w_j e^(-k_j (u - t))
 *   dt du, the sensitivity of the spot's covariance mu(u) = xi(u)^{3/2} A(u) to the forward
 *   variance it is read at, against the spot's covariance with that variance.
 *
 * With v the total variance and sigma = sqrt(v / T), the skew is
 * sigma [C^{x xi} / (2 v^2) + (4 C^mu v - 3 (C^{x xi})^2) / (8 v^3)] and the curvature
 * sigma (4 C^mu v + C^{xi xi} v - 6 (C^{x xi})^2) / (8 v^4). The integrals are taken on a grid
 * of the expiry. The independent part adds s_T / (6 sqrt T) to the skew and
 * k_T / (24 sigma T) to the curvature, for its skewness and excess kurtosis over the expiry's
 * independent days, held in the Gram-Charlier region.
 *
 * Refuses what start_from_law refuses of a state, a backbone other than one, since the
 * expansion reads the log of a price, an expiry that is not positive and finite, and a forward
 * variance that is not positive at some time before the expiry.
 */
[[nodiscard]] ORES_ANALYTICS_QUANT_EXPORT std::expected<law_smile, std::string>
smile_from_law(const domain::volatility_state& state,
               double years,
               const latent_surface_start_settings& settings = {});

/**
 * @brief The eSSVI slice at an expiry @p years away that has a smile's ATM level, skew and
 * curvature, held inside its butterfly bounds.
 *
 * At the money a slice has the slope rho psi / (2 sqrt(theta T)) and the half second derivative
 * psi^2 (1 - 2 rho^2) / (8 theta sqrt(theta T)) in implied volatility, so
 * rho psi = 2 S sqrt(theta T) and psi^2 = 8 C theta sqrt(theta T) + 2 (rho psi)^2. Rho is held
 * in [-0.99, 0.99], psi at least 0.01 sqrt(theta), and psi below the butterfly conditions of
 * Gatheral and Jacquier (2014) written in psi, psi (1 + |rho|) < 4 and
 * psi^2 (1 + |rho|) <= 4 theta, with a margin of one percent: a slice gives up curvature, and
 * with it skew, rather than admit arbitrage.
 */
[[nodiscard]] ORES_ANALYTICS_QUANT_EXPORT essvi_slice match_essvi_slice(const law_smile& smile,
                                                                        double years) noexcept;

/**
 * @brief The SSVI surface a latent surface starts at: where its underlying's law puts it.
 *
 * Each expiry's ATM total variance is the variance the state forecasts to it, times its years,
 * and its smile is the law's, matched to an eSSVI slice by match_essvi_slice. SSVI holds one
 * rho and one eta for every expiry, so the surface takes the mean over the expiries of each
 * slice's rho eta and eta^2, with eta = psi / sqrt(theta) at gamma one half, until the
 * generator holds a slice per expiry. Eta is held in [0.01, 1.4] and rho in [-0.99, 0.99],
 * inside the bounds the generator keeps them in. With gamma one half the butterfly condition
 * theta phi^2 (1 + |rho|) <= 4 of Gatheral and Jacquier (2014) reads eta^2 (1 + |rho|) <= 4,
 * which those bounds keep at 3.9 at most. Their other condition, theta phi (1 + |rho|) < 4, reads
 * eta sqrt(theta) (1 + |rho|) < 4 and binds at a long, volatile expiry, so eta is also held below
 * 4 / (1.99 sqrt(theta)) at the longest expiry.
 *
 * Refuses a state with no factor or more than it can carry, a factor whose variance is not
 * finite, whose long-run variance, reversion or volatility of variance is negative or not
 * finite, whose variance is below zero without reverting, or whose correlation lies outside
 * [-1, 1], a factor correlation outside [-1, 1], a total variance that is not positive, a
 * backbone other than one, since the smile law reads the log of a price, no expiry, expiries that
 * do not rise strictly in years, an expiry the state forecasts no positive variance to, which
 * factors reverting at different speeds can give, and a forward variance that is not positive
 * before an expiry.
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
