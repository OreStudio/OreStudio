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
#ifndef ORES_ANALYTICS_QUANT_SERVICE_SSVI_CALIBRATION_ENGINE_HPP
#define ORES_ANALYTICS_QUANT_SERVICE_SSVI_CALIBRATION_ENGINE_HPP

#include "ores.analytics.quant/export.hpp"
#include "ores.analytics.quant/math/fx_delta.hpp"
#include "ores.analytics.quant/math/fx_smile_quotes.hpp"
#include "ores.analytics.quant/service/essvi_surface.hpp"
#include <expected>
#include <span>
#include <string>
#include <variant>
#include <vector>

namespace ores::analytics::quant::service {

enum class ssvi_quote_kind { atm, risk_reversal, butterfly, strike };

/// One contributor's volatility for a pillar, with the weight it carries in the fit.
struct ssvi_contribution final {
    double volatility = 0.0;
    double weight = 1.0;
};

/// A quoted point of one expiry. A pillar with no contribution counts as absent.
struct ssvi_pillar final {
    std::string point_id;
    ssvi_quote_kind kind = ssvi_quote_kind::atm;
    /// The pillar's delta, such as 0.25; read only for a risk reversal or a butterfly.
    double delta = 0.0;
    /// log(K / F); read only for a strike pillar.
    double log_moneyness = 0.0;
    std::vector<ssvi_contribution> contributions;
};

struct ssvi_expiry_quotes final {
    std::string expiry_id;
    double years = 0.0;
    math::fx_market market{};
    math::fx_quote_convention convention{};
    std::vector<ssvi_pillar> pillars;
};

struct ssvi_grid_expiry final {
    std::string expiry_id;
    double years = 0.0;
    /// The market and convention an ATM or a delta strike is resolved in. A grid of fixed
    /// log-moneyness strikes needs neither.
    math::fx_market market{};
    math::fx_quote_convention convention{};
};

/// A grid strike at a fixed log(K / F).
struct ssvi_log_moneyness_strike final {
    double value = 0.0;
};

/// The at-the-money strike of the grid expiry, in its convention.
struct ssvi_atm_strike final {};

/// The strike whose delta, at the surface's volatility there, is the stated delta.
struct ssvi_delta_strike final {
    math::fx_delta_type type = math::fx_delta_type::spot;
    math::option_side side = math::option_side::call;
    /// The size of the delta, such as 0.25.
    double delta = 0.0;
};

struct ssvi_grid_strike final {
    std::string strike_id;
    std::variant<ssvi_log_moneyness_strike, ssvi_atm_strike, ssvi_delta_strike> at;
};

struct ssvi_request final {
    /// In strictly increasing order of years.
    std::vector<ssvi_expiry_quotes> expiries;
    std::vector<ssvi_grid_expiry> grid_expiries;
    std::vector<ssvi_grid_strike> grid_strikes;
    /// The largest absolute error of a pillar, in volatility, that is not reported.
    double pillar_tolerance = 0.0;
};

struct ssvi_pillar_fit final {
    std::string point_id;
    std::string expiry_id;
    /// The weighted mean of the contributions.
    double quoted = 0.0;
    double fitted = 0.0;
    double error = 0.0;
    /// The strikes the label resolved to on the fitted smile: one for an ATM or a strike, put then
    /// call for a wing.
    std::vector<double> strikes;
    bool beyond_tolerance = false;
};

struct ssvi_grid_point final {
    std::string expiry_id;
    std::string strike_id;
    /// log(K / F) the strike resolved to at the expiry.
    double log_moneyness = 0.0;
    double total_variance = 0.0;
    double volatility = 0.0;
};

enum class ssvi_arbitrage_kind { calendar, butterfly };

struct ssvi_violation final {
    ssvi_arbitrage_kind kind = ssvi_arbitrage_kind::calendar;
    std::string expiry_id;
    std::string description;
};

struct ssvi_calibration final {
    /// One eSSVI slice for each quoted expiry, in expiry order, on a ladder of one underlying.
    essvi_surface surface;
    std::vector<ssvi_pillar_fit> pillars;
    std::vector<ssvi_grid_point> grid;
    std::vector<ssvi_violation> violations;
    /// Whether every expiry's slice search stopped within its tolerance.
    bool converged = false;
};

/**
 * @brief Fits an eSSVI slice to the weighted quotes of each expiry and samples the output grid.
 *
 * Each expiry is the shared slice search (search_essvi_slice) over its theta, rho and psi, with
 * the expiry's own quotes read off the slice in its convention: the ATM and each delta's risk
 * reversal and butterfly. Every expiry of a pair is an option on one underlying, so the ladder
 * links them: each slice is searched only among the slices free of butterfly arbitrage and of
 * calendar arbitrage against the expiry before it. What the quotes ask beyond that shows as the
 * error of their pillars. The fit runs from the shortest expiry out, so a slice that fits its own
 * quotes badly bounds every later slice, and the error it causes shows on the later expiries'
 * pillars, not on its own. The violations of the result are what holding cannot remove: an
 * expiry whose ATM total variance does not rise. A grid expiry between two quoted ones takes
 * theta, psi and rho psi linearly between them, so it is calendar-free whenever they are.
 *
 * An ATM or a delta grid strike is solved on the fitted smile of its grid expiry, in that
 * expiry's market and convention.
 *
 * Refuses an expiry with neither an ATM and a risk reversal and butterfly at one delta, nor
 * three strike pillars, naming the expiry and what it lacks, a grid expiry outside the quoted
 * expiries, and an ATM or a delta grid strike at a grid expiry with no market.
 */
ORES_ANALYTICS_QUANT_EXPORT std::expected<ssvi_calibration, std::string>
calibrate_ssvi(const ssvi_request& request);

/**
 * @brief Fits every request of a set, and answers each in the order of the set.
 *
 * A fit reads its own request and nothing else, so the set is fitted in one pass with no state
 * shared between two surfaces, and a request that is refused costs its own answer and no more.
 * The fits run one after another on the caller's thread.
 */
ORES_ANALYTICS_QUANT_EXPORT std::vector<std::expected<ssvi_calibration, std::string>>
calibrate_ssvi_batch(std::span<const ssvi_request> requests);

}

#endif
