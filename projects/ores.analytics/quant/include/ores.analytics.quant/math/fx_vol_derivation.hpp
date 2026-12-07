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
#ifndef ORES_ANALYTICS_QUANT_MATH_FX_VOL_DERIVATION_HPP
#define ORES_ANALYTICS_QUANT_MATH_FX_VOL_DERIVATION_HPP

#include "ores.analytics.quant/export.hpp"
#include "ores.analytics.quant/math/fx_smile_quotes.hpp"
#include "ores.analytics.quant/math/return_moments.hpp"
#include "ores.analytics.quant/math/volatility_measurement.hpp"
#include <expected>
#include <optional>
#include <span>
#include <string>
#include <vector>

namespace ores::analytics::quant::math {

/// One expiry to quote: its label, its length and its convention.
struct fx_expiry final {
    std::string label;
    double years;
    fx_quote_convention convention;
    /// The forward the quotes are read against; with no rates, the spot itself.
    fx_market market{.spot = 1.0, .domestic_discount = 1.0, .foreign_discount = 1.0};
};

/// The authored choices of a derivation.
struct fx_derivation_settings final {
    shape_prior prior{.shape = {.skewness = 0.0, .excess_kurtosis = 1.0}, .weight = 500.0};
    /// Scales the realised level, for the volatility risk premium no free source publishes.
    double level_multiplier = 1.0;
    double trading_days_per_year = 252.0;
    /// The shortest window the level is read over, in returns.
    int minimum_window = 21;
    /// How many robust standard deviations from the median a return may lie before the shape
    /// reads it at that distance, or nothing to read every return as it is.
    std::optional<double> shape_clip = 8.0;
    /// How fast the daily shape fades over an expiry: one for independent days, less for days
    /// whose variance clusters.
    double shape_decay = 0.85;
};

/**
 * @brief The FX derivation's settings, in the measurement engine's terms.
 *
 * The transform is the log return, which is what makes a pair's quotes a volatility. The mapping
 * is public because the synthetic layer reports a pair's reach with the engine's window rule, and
 * the reach and the level must not disagree.
 */
[[nodiscard]] ORES_ANALYTICS_QUANT_EXPORT measurement_settings
measurement_of(const fx_derivation_settings& settings);

/**
 * @brief The returns an expiry's level is read over: its length in trading days, and never
 * fewer than the settings' minimum window, or than the two a sample variance needs.
 *
 * The one rule for how much history an expiry needs, so the reach a source reports and the
 * window its quotes are read over cannot disagree.
 */
[[nodiscard]] ORES_ANALYTICS_QUANT_EXPORT int
fx_derivation_window(double years, const fx_derivation_settings& settings);

/// What an expiry's quotes were derived from, beside the quotes.
struct derived_fx_expiry final {
    std::string label;
    fx_smile_quotes quotes;
    gram_charlier_smile smile;
    /// The returns the level was read over.
    int window;
};

/// The quotes of every expiry, each one or why it could not be derived.
struct fx_derivation final {
    return_moments moments;
    return_shape shape;
    std::vector<std::expected<derived_fx_expiry, std::string>> expiries;
};

/// One cell of the grid derive_grid fills: an expiry's quotes on one day, or nothing.
struct fx_derived_cell final {
    fx_smile_quotes quotes{};
    bool quoted = false;
};

/**
 * @brief The quotes of every day of @p returns at once, for every expiry.
 *
 * The same model the day-at-a-time function applies, arranged for a caller that needs many days:
 * the moments of a day's prefix, and of an expiry's window, come from prefix sums of the first
 * four powers of the returns, so a day costs the same whether its window is a week or ten years
 * and no window is walked twice. The shrink, the Gram-Charlier clamp, the smile and the five
 * labels are the model's, unchanged, and the grid agrees cell for cell with the day-at-a-time
 * answer.
 *
 * @param out One cell per day per expiry, day-major: =day * expiries.size() + expiry=, where a
 * day is the returns up to and including it. A cell is left unquoted where the day holds too few
 * returns for the expiry's window and where the day has no spread, which are the cases the
 * day-at-a-time function refuses the expiry for. Its size must be the product.
 */
[[nodiscard]] ORES_ANALYTICS_QUANT_EXPORT std::expected<void, std::string>
derive_grid(std::span<const double> returns,
            std::span<const fx_expiry> expiries,
            const fx_derivation_settings& settings,
            std::span<fx_derived_cell> out);

/**
 * @brief The quotes of a pair inferred from its daily log returns.
 *
 * The level of an expiry is the realised volatility over the last window of the
 * expiry's length, never shorter than the minimum, times the multiplier. The shape
 * is read over every return held and shrunk toward the prior, then scaled to the
 * expiry's length in trading days and held inside the Gram-Charlier region. The
 * quotes are the Backus, Foresi, Li and Wu smile read in the expiry's convention.
 * Refuses a sample with no moments; an expiry whose window the sample does not
 * cover is refused alone.
 */
ORES_ANALYTICS_QUANT_EXPORT std::expected<fx_derivation, std::string>
derive_fx_quotes(std::span<const double> daily_log_returns,
                 std::span<const fx_expiry> expiries,
                 const fx_derivation_settings& settings);

}

#endif
