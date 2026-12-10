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
#include "ores.analytics.quant/service/essvi_surface.hpp"
#include <array>
#include <cstddef>
#include <cstdint>
#include <expected>
#include <span>
#include <string>
#include <string_view>
#include <vector>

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
 * sigma (4 C^mu v + C^{xi xi} v - 6 (C^{x xi})^2) / (8 v^4). The integrals are taken on 512
 * steps of the expiry by Simpson's rule (surface_law). The independent part adds s_T / (6 sqrt T)
 * to the skew and k_T / (24 sigma T) to the curvature, for its skewness and excess kurtosis over
 * the expiry's independent days, held in the Gram-Charlier region.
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
 * rho psi = 2 S sqrt(theta T) and psi^2 = 8 C theta sqrt(theta T) + 2 (rho psi)^2, with psi
 * at least |rho psi| / essvi_rho_bound. The slice is then held alone by hold_essvi_slice: it gives
 * up curvature, and with it skew, rather than admit butterfly arbitrage.
 */
[[nodiscard]] ORES_ANALYTICS_QUANT_EXPORT essvi_slice match_essvi_slice(const law_smile& smile,
                                                                        double years) noexcept;

/**
 * @brief A bound or clamp that shaped a reading of the law, as a bit of law_reading::held_by.
 */
enum class law_bound : std::uint8_t {
    /// The independent part's skewness and kurtosis were held in the Gram-Charlier region.
    gram_charlier = 1,
    /// The smile curved down past what a slice can show, so psi is what the skew alone needs.
    curvature_floor = 2,
    /// |rho| was held at essvi_rho_bound.
    rho_bound = 4,
    /// Psi was raised to essvi_psi_floor sqrt(theta).
    psi_floor = 8,
    /// Psi was lowered to the butterfly bounds, giving up curvature.
    butterfly = 16,
    /// The slice was moved to stay free of calendar arbitrage against the expiry before it.
    calendar = 32,
};

/// Whether the bits of a reading hold @p bound.
[[nodiscard]] constexpr bool held_by(std::uint8_t bits, law_bound bound) noexcept {
    return (bits & static_cast<std::uint8_t>(bound)) != 0;
}

/**
 * @brief How the law reads one expiry: the smile, its parts, the slice matched to it and the
 * slice the bounds held.
 */
struct law_reading final {
    law_smile smile;
    /// The forward variance expansion's part of the skew and the curvature. The rest of the
    /// smile's is the independent part's.
    double expansion_skew = 0.0;
    double expansion_curvature = 0.0;
    /// A rate's backbone's part of the skew and the curvature, read at the expiry's forward; zero
    /// for a price and for a normal rate.
    double backbone_skew = 0.0;
    double backbone_curvature = 0.0;
    /// The independent part's skewness and excess kurtosis over the expiry's days, as held.
    double skewness = 0.0;
    double excess_kurtosis = 0.0;
    /// The slice with the smile's level, skew and curvature, before any bound but rho's.
    essvi_slice matched;
    /// The slice the surface takes as its target.
    essvi_slice held;
    /// The law_bound bits that shaped the reading.
    std::uint8_t held_by = 0;
};

/**
 * @brief A setting the law reads: its value, where it is set, and the bound it acts through.
 */
struct smile_law_setting final {
    /// A stable name a reader labels.
    std::string_view name;
    double value = 0.0;
    /// The source file that fixes the value.
    std::string_view set_in;
    /// The law_bound the setting acts through, or zero for a setting that bounds nothing.
    std::uint8_t bound = 0;
};

/// Every setting the law reads, in the order the law reads them.
[[nodiscard]] ORES_ANALYTICS_QUANT_EXPORT std::array<smile_law_setting, 10>
smile_law_settings(const latent_surface_start_settings& settings = {}) noexcept;

/**
 * @brief What a law's expiries are options on, and how it reads its underlying's state.
 *
 * A price is read by the log, in Black volatility over log-moneyness, its expiries on one
 * underlying. A rate is read in Bachelier volatility over the strike's distance from the forward,
 * each expiry's underlying moving as the rate does times its scale, as a swaption pillar's swap
 * rate moves by its projection factor. Every rate's state is read as a normal rate's, whatever
 * its backbone, as the projection reads it.
 */
struct law_underlying final {
    expiry_ladder ladder = expiry_ladder::one_underlying;
    /// One scale for each expiry for a rate; empty for a price.
    std::vector<double> normal_scales;
};

/**
 * @brief The law of one surface's expiries, read on every tick without allocating.
 *
 * The expiries share one grid from now to the longest expiry. Each span between two expiries is
 * cut into an even number of steps, at least sixteen and none longer than the longest expiry over
 * 512, so one expiry on its own is read on 512 steps. The forward variance curve, its powers and
 * the spot's memory of it, sum_j rho_j w_j B_j(u), are taken once on that grid as columns, the
 * memory by trapezoids. Each expiry then takes its three integrals by Simpson's rule on each span
 * up to it, stepping each kernel back from the expiry by multiplication alone, since
 * G_i(s + h) = e^(-k_i h) G_i(s) + G_i(h). The rule matters at a short expiry, whose curvature is
 * a difference of nearly equal integrals.
 *
 * The buffers are sized by make, so read allocates nothing but the message of a refusal. A law
 * belongs to the thread that reads it: read writes its buffers, and the spans readings, expiries
 * and slices return show the last read and change with the next.
 */
class ORES_ANALYTICS_QUANT_EXPORT surface_law final {
public:
    /**
     * @brief The law of these expiries, its grid laid out.
     *
     * Refuses no expiry, expiries that are not finite or do not rise strictly in years from
     * zero, and normal scales that do not name one positive, finite scale for each expiry.
     */
    [[nodiscard]] static std::expected<surface_law, std::string>
    make(std::span<const latent_surface_expiry> expiries, law_underlying underlying = {});

    /**
     * @brief Reads every expiry's smile and slice from a state: the smiles of smile_from_law,
     * matched by match_essvi_slice and held by hold_essvi_surface on the law's ladder.
     *
     * A rate whose backbone beta is not zero moves as its level to the power beta, which adds
     * beta sigma / (2 F) to each expiry's skew and sigma beta (beta - 2) / (12 F^2) to its
     * curvature, with sigma its ATM Bachelier volatility and F its forward; the terms are the
     * expansion of normal SABR in the strike's distance (Hagan et al. 2002), whose cross terms
     * with the volatility's own cancel at second order.
     *
     * Refuses what start_from_law refuses of a state, but for the backbone of a rate read in
     * Bachelier volatility, and, for a rate whose backbone is not zero, forwards that do not name
     * one positive, finite forward for each expiry. A refused read leaves the smiles and slices
     * unspecified.
     *
     * @param forwards Each expiry's forward, for a rate whose backbone is not zero; unread
     * otherwise.
     */
    [[nodiscard]] std::expected<void, std::string>
    read(const domain::volatility_state& state,
         const latent_surface_start_settings& settings = {},
         std::span<const double> forwards = {});

    /// How the last read read each expiry.
    [[nodiscard]] std::span<const law_reading> readings() const noexcept {
        return readings_;
    }

    /// Each expiry with its held slice from the last read.
    [[nodiscard]] std::span<const essvi_expiry> expiries() const noexcept {
        return held_;
    }

    /// The held slices alone, in expiry order.
    [[nodiscard]] std::span<const essvi_slice> slices() const noexcept {
        return slices_;
    }

private:
    surface_law() = default;

    std::vector<double> years_;
    /// The node each expiry ends at.
    std::vector<std::size_t> ends_;
    /// How many steps each span between two expiries is cut into.
    std::vector<std::size_t> segment_steps_;

    /// Each node's Simpson weight in the span it closes or lies inside, and, for a node that opens
    /// a span, its weight in that span.
    std::vector<double> own_weight_;
    std::vector<double> onward_weight_;
    /// The forward variance xi at each node to the powers the integrals read.
    std::vector<double> xi_root_;
    std::vector<double> xi_three_halves_;
    std::vector<double> xi_squared_;
    /// The spot's covariance with the forward variances, accumulated to each node.
    std::vector<double> memory_;
    /// Each factor's e^(-k h) and G(h) = (1 - e^(-k h)) / k over the step ending at each node.
    std::array<std::vector<double>, domain::most_variance_factors> step_decay_;
    std::array<std::vector<double>, domain::most_variance_factors> step_kernel_;

    expiry_ladder ladder_ = expiry_ladder::one_underlying;
    /// Each expiry's scale for a rate read in Bachelier volatility; empty for a price.
    std::vector<double> scales_;

    std::vector<law_reading> readings_;
    std::vector<essvi_expiry> held_;
    std::vector<essvi_slice> slices_;
};

/**
 * @brief The eSSVI surface an underlying's law gives: where a latent surface starts, and what it
 * follows on every tick after.
 *
 * Each expiry's ATM total variance is the variance the state forecasts to it, times its years,
 * and its smile is the law's, matched to a slice by match_essvi_slice. The slices are then held
 * in expiry order by hold_essvi_surface, so the surface is free of butterfly and calendar
 * arbitrage. It reads a surface_law once; a surface that follows its law on every tick keeps
 * one instead.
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
[[nodiscard]] ORES_ANALYTICS_QUANT_EXPORT std::expected<essvi_surface, std::string>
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
 * @brief The law of one swap tenor of a latent swaption surface: its expiries on underlyings of
 * their own, each read in Bachelier volatility with its pillar's projection factor at the short
 * rate's level reversion as its scale.
 *
 * Refuses what surface_law::make refuses, and a pillar projection_factor refuses.
 */
[[nodiscard]] ORES_ANALYTICS_QUANT_EXPORT std::expected<surface_law, std::string>
swaption_tenor_law(std::span<const latent_surface_expiry> expiries,
                   double term_years,
                   double level_reversion);

/**
 * @brief The surface one swap tenor of a latent swaption surface starts at.
 *
 * Each expiry's ATM total variance is the pillar's ATM normal volatility squared times its years,
 * a normal total variance on the generator's scale, and its smile is the short rate's law read
 * by swaption_tenor_law: a skew from the rate's correlation with its variance and a curvature
 * from its variance's volatility, the normal SABR smile in the limit of a short expiry. Each
 * slice is held alone, so the ATM total variance may fall from one expiry to the next, as a
 * short rate whose variance falls gives at a long expiry.
 *
 * Refuses what swaption_tenor_law and surface_law::read refuse, among them a short rate whose
 * backbone is not zero, as a square-root or lognormal rate's, given no forwards.
 *
 * @param forwards Each expiry's forward swap rate; required for a short rate whose backbone is
 * not zero, unread for a normal one.
 */
[[nodiscard]] ORES_ANALYTICS_QUANT_EXPORT std::expected<essvi_surface, std::string>
start_swaption_tenor(const domain::volatility_state& state,
                     std::span<const latent_surface_expiry> expiries,
                     double term_years,
                     std::span<const double> forwards = {});

}

#endif
