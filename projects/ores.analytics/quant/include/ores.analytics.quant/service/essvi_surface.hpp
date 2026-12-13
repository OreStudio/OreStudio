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
#ifndef ORES_ANALYTICS_QUANT_SERVICE_ESSVI_SURFACE_HPP
#define ORES_ANALYTICS_QUANT_SERVICE_ESSVI_SURFACE_HPP

#include "ores.analytics.quant/export.hpp"
#include <cstdint>
#include <expected>
#include <functional>
#include <optional>
#include <span>
#include <string>
#include <vector>

namespace ores::analytics::quant::service {

/**
 * @brief One slice of an eSSVI surface (Hendriks and Martini 2019): its ATM total variance
 * theta, its skew rho and its curvature psi = theta phi(theta).
 */
struct essvi_slice final {
    double theta = 0.0;
    double rho = 0.0;
    double psi = 0.0;
};

/// One expiry of an eSSVI surface.
struct essvi_expiry final {
    std::string expiry_id;
    double years = 0.0;
    essvi_slice slice;
};

/**
 * @brief What the expiries of a surface are options on, which decides whether calendar
 * arbitrage binds them.
 */
enum class expiry_ladder : std::uint8_t {
    /// Every expiry is an option on one underlying, as an FX pair's: each slice's total variance
    /// adds a forward variance to the one before, and no slice may cross the one before it.
    one_underlying,
    /**
     * Each expiry is an option on an underlying of its own, as each expiry of a swaption tenor is
     * on a different forward swap: no static arbitrage links two expiries, so each slice is held
     * alone and its total variance need not rise.
     */
    own_underlyings,
};

/// An eSSVI surface: a slice per expiry, in expiry order.
struct essvi_surface final {
    std::vector<essvi_expiry> expiries;
    expiry_ladder ladder = expiry_ladder::one_underlying;
};

/// The largest |rho| a held slice takes.
inline constexpr double essvi_rho_bound = 0.99;
/// How far inside the butterfly bounds a held slice stays: one percent.
inline constexpr double essvi_butterfly_margin = 0.99;
/// The least psi a held slice takes, as a multiple of sqrt(theta): a nearly flat smile.
inline constexpr double essvi_psi_floor = 0.01;
/// The relative slack the calendar conditions allow a slice against the one before it.
inline constexpr double essvi_calendar_tolerance = 1e-12;

/**
 * @brief The total implied variance of a slice at the log-moneyness @p k:
 * theta / 2 (1 + rho phi k + sqrt((phi k + rho)^2 + 1 - rho^2)), with phi = psi / theta.
 */
[[nodiscard]] ORES_ANALYTICS_QUANT_EXPORT double essvi_total_variance(const essvi_slice& slice,
                                                                      double k) noexcept;

/**
 * @brief Whether a slice is free of butterfly arbitrage: the conditions of Gatheral and Jacquier
 * (2014) written in psi, psi (1 + |rho|) < 4 and psi^2 (1 + |rho|) <= 4 theta.
 */
[[nodiscard]] ORES_ANALYTICS_QUANT_EXPORT bool
essvi_butterfly_free(const essvi_slice& slice) noexcept;

/**
 * @brief Whether a slice is free of calendar arbitrage against the slice of the expiry before
 * it, by three conditions: theta rises, phi = psi / theta does not, and
 * |rho psi - rho' psi'| <= psi - psi', with the primes the earlier slice's.
 *
 * Phi not rising is the condition Gatheral and Jacquier (2014) give for SSVI, and the bound on
 * rho psi is of Hendriks and Martini (2019). Together they kept every one of 26,692 random pairs
 * of slices from crossing on a grid of log-moneyness, while either alone let pairs cross; the
 * evidence is essvi_calendar_conditions.py beside the task that measured it. They are sufficient
 * on that evidence and not necessary.
 */
[[nodiscard]] ORES_ANALYTICS_QUANT_EXPORT bool
essvi_calendar_free(const essvi_slice& earlier, const essvi_slice& later) noexcept;

/**
 * @brief The slice nearest @p wanted that is free of butterfly arbitrage and, given the slice of
 * the expiry before it, of calendar arbitrage against it.
 *
 * Psi is held at least essvi_psi_floor sqrt(theta), rho inside essvi_rho_bound, and psi below
 * the butterfly bounds with essvi_butterfly_margin, giving up curvature, and with it skew, rather
 * than admit arbitrage. Against an earlier slice, psi is held between the earlier psi and the
 * earlier phi times theta, and rho psi within psi less the earlier psi of the earlier rho psi;
 * where the butterfly bounds then bind, the slice moves toward the earlier slice's psi and
 * rho psi, which is always free of both. Theta is kept. A theta that does not rise above the
 * earlier one admits no calendar-free slice, so the slice is held alone, and essvi_violations
 * reports the calendar arbitrage; a caller that needs a calendar-free surface refuses such a theta
 * first.
 */
[[nodiscard]] ORES_ANALYTICS_QUANT_EXPORT essvi_slice
hold_essvi_slice(const essvi_slice& wanted, const std::optional<essvi_slice>& earlier) noexcept;

/**
 * @brief Holds every slice of a surface: in expiry order, each against the one before it, for
 * one underlying, and each alone for expiries on underlyings of their own.
 */
ORES_ANALYTICS_QUANT_EXPORT void
hold_essvi_surface(std::span<essvi_expiry> expiries,
                   expiry_ladder ladder = expiry_ladder::one_underlying) noexcept;

/**
 * @brief The slice of a surface at any time to expiry.
 *
 * At a quoted expiry, its own slice. Between two, theta, psi and rho psi each taken linearly in
 * years: two calendar-free slices bound every slice between them by the same conditions, so the
 * surface stays calendar-free where its expiries are. Before the first expiry or after the last,
 * the nearest slice at its volatility: theta in proportion to years, rho kept, and psi kept in
 * proportion to root theta.
 *
 * @pre @p expiries is not empty and rises strictly in years, and @p years is above zero.
 */
[[nodiscard]] ORES_ANALYTICS_QUANT_EXPORT essvi_slice
essvi_slice_at(std::span<const essvi_expiry> expiries, double years) noexcept;

/// The kind of static arbitrage a surface admits.
enum class essvi_arbitrage_kind { calendar, butterfly };

/// One slice that admits arbitrage, alone or against the slice before it.
struct essvi_violation final {
    essvi_arbitrage_kind kind = essvi_arbitrage_kind::butterfly;
    std::string expiry_id;
};

/**
 * @brief Every slice of a surface that admits static arbitrage: a slice essvi_butterfly_free
 * refuses, and, on a ladder of one underlying, a slice essvi_calendar_free refuses against the
 * slice before it. Empty when the surface is free of both.
 */
[[nodiscard]] ORES_ANALYTICS_QUANT_EXPORT std::vector<essvi_violation>
essvi_violations(const essvi_surface& surface);

/**
 * @brief One quote a slice is fitted to: a volatility at a money coordinate, with its weight.
 *
 * The money is the coordinate the slice reads, in the caller's own unit: log(K / F) for a price
 * quoted in Black volatility, K - F for a rate quoted in normal volatility. The total variance a
 * quote states is its volatility squared times the expiry's years, whatever the unit.
 */
struct essvi_quote final {
    double money = 0.0;
    double volatility = 0.0;
    double weight = 1.0;
};

/// A slice fitted to one expiry's quotes, and how far the quotes are from it.
struct essvi_slice_fit final {
    essvi_slice slice;
    /// The largest absolute distance of a quote from the slice, in volatility.
    double max_error = 0.0;
    /// Whether the search stopped at a point no step improves, rather than running out of steps.
    bool converged = false;
};

/**
 * @brief The residuals of a slice search: for the slice, one weighted residual per quote, written
 * into the span. A quote the slice cannot be read at is given a large residual, not a NaN.
 */
using essvi_residuals = std::function<void(const essvi_slice&, std::span<double>)>;

/// How a slice search moves and where it stops.
struct essvi_search_options final {
    /// The forward-difference step, as a part of each parameter's own scale. A caller whose
    /// residuals are solved to a tolerance of their own takes a step long enough not to
    /// difference that noise.
    double difference_step = 1e-7;
    /// The search stops when a step lowers the sum of squares by less than this part of it, or
    /// by less than absolute_tolerance.
    double tolerance = 1e-12;
    double absolute_tolerance = 0.0;
    int max_iterations = 200;
    /**
     * Whether every slice the search visits is held by hold_essvi_slice, against @c earlier when
     * it is given: a fit on a ladder of one underlying searches only slices free of butterfly
     * arbitrage and of calendar arbitrage against the expiry before.
     */
    bool held = false;
    std::optional<essvi_slice> earlier;
    /// The parameters the search does not move: each stays at its value from start to end. A
    /// pin is a person's decision and wins over the hold, so a held search with a pin can visit a
    /// slice the hold would have moved; the butterfly and calendar checks still report it.
    std::optional<double> pinned_rho;
    std::optional<double> pinned_psi;
};

/// Where a slice search stopped, and the sum of squares there.
struct essvi_slice_search final {
    essvi_slice slice;
    double value = 0.0;
    bool converged = false;
};

/**
 * @brief Searches one eSSVI slice by Levenberg-Marquardt from @p start, minimising the sum of
 * squares of @p residuals.
 *
 * Rho is held inside essvi_rho_bound and psi at essvi_psi_floor root theta or above. Unless the
 * options hold it, the search does not keep the slice inside the butterfly bounds: it reports
 * what the quotes imply. Every slice fit, of whatever quotes, is this search with residuals of
 * its own.
 */
[[nodiscard]] ORES_ANALYTICS_QUANT_EXPORT essvi_slice_search
search_essvi_slice(const essvi_residuals& residuals,
                   std::size_t residual_count,
                   const essvi_slice& start,
                   const essvi_search_options& options = {});

/**
 * @brief Fits one eSSVI slice to an expiry's quotes by weighted least squares in volatility.
 *
 * Theta, rho and psi are searched together by Levenberg-Marquardt, from theta at the quote
 * nearest the money, rho at zero and psi at a tenth of root theta. Rho is held inside
 * essvi_rho_bound and psi at essvi_psi_floor root theta or above; the fit does not hold the slice
 * inside the butterfly bounds, but reports what the quotes imply, which essvi_violations reads.
 *
 * Refuses an expiry whose years are not positive and finite, fewer than three quotes at
 * distinct money, and a quote whose volatility is not positive and finite or whose weight is
 * not positive and finite.
 */
[[nodiscard]] ORES_ANALYTICS_QUANT_EXPORT std::expected<essvi_slice_fit, std::string>
fit_essvi_slice(std::span<const essvi_quote> quotes, double years);

/// The parameters of a slice a person fixed, which a fit keeps rather than searches.
struct essvi_slice_pins final {
    std::optional<double> rho;
    std::optional<double> psi;
};

/**
 * @brief Fits one eSSVI slice as fit_essvi_slice does, keeping each pinned parameter at its value.
 *
 * A pinned parameter is one fewer the quotes must fix, so a slice with one pin needs quotes at
 * two distinct monies and a slice with both needs one. Refuses a pinned rho outside
 * essvi_rho_bound and a pinned psi that is not positive and finite.
 */
[[nodiscard]] ORES_ANALYTICS_QUANT_EXPORT std::expected<essvi_slice_fit, std::string>
fit_essvi_slice(std::span<const essvi_quote> quotes, double years, const essvi_slice_pins& pins);

}

#endif
