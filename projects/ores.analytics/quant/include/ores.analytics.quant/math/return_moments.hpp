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
#ifndef ORES_ANALYTICS_QUANT_MATH_RETURN_MOMENTS_HPP
#define ORES_ANALYTICS_QUANT_MATH_RETURN_MOMENTS_HPP

#include "ores.analytics.quant/export.hpp"
#include <array>
#include <expected>
#include <optional>
#include <span>
#include <string>

namespace ores::analytics::quant::math {

/**
 * @brief The first four moments of a sample of returns.
 *
 * The stdev is the sample one, over n - 1. The skewness m3 / m2^1.5 and the excess
 * kurtosis m4 / m2^2 - 3 use the central moments over n.
 */
struct return_moments final {
    int count;
    double mean;
    double stdev;
    double skewness;
    double excess_kurtosis;
};

/// The moments of a sample, refused below four returns or with no spread.
ORES_ANALYTICS_QUANT_EXPORT std::expected<return_moments, std::string>
moments_of(std::span<const double> returns);

/**
 * @brief The same moments, from the sums of a sample's first four powers.
 *
 * A caller that walks a long sample once, or that holds prefix sums so a window costs a
 * subtraction, cannot hand the engine the sample itself. It hands the four sums instead, and the
 * answer is the one moments_of gives, up to the rounding the two arrangements move.
 *
 * Refused for the same two samples moments_of refuses: fewer than four returns, and no spread.
 */
ORES_ANALYTICS_QUANT_EXPORT std::expected<return_moments, std::string> moments_from_power_sums(
    int count, double sum, double sum_of_squares, double sum_of_cubes, double sum_of_fourth_powers);

/// The sums of the first four powers of a sample, taken in the sample's order.
[[nodiscard]] ORES_ANALYTICS_QUANT_EXPORT std::array<double, 4>
power_sums_of(std::span<const double> returns) noexcept;

/// The band a sample's returns are held to before its shape is read.
struct clip_limits final {
    double low;
    double high;
};

/**
 * @brief The band of @p deviations robust standard deviations about the median of a sample.
 *
 * The centre is the median and the scale is the median absolute deviation times 1.4826, which is
 * the standard deviation of a normal sample (Hampel, 1974, Journal of the American Statistical
 * Association 69(346)). Neither moves when a handful of returns are extreme, which the mean and
 * the standard deviation both do. The median of an even sample is the upper of its two middle
 * values.
 *
 * @param sorted The sample in ascending order.
 * @return The band, or nothing for an empty sample or one whose median absolute deviation is
 * zero, where more than half of the returns are one value and no scale can be read.
 */
[[nodiscard]] ORES_ANALYTICS_QUANT_EXPORT std::optional<clip_limits>
robust_limits(std::span<const double> sorted, double deviations);

/**
 * @brief The sums of the first four powers of a sample, with each return outside a band moved
 * to the band's nearer edge.
 *
 * A return moved to the edge stays in the sample as a large return, so the tails keep their
 * weight and lose only their reach (Dixon, 1960, Annals of Mathematical Statistics 31(2)). The
 * sums are corrected from those of the whole sample, one tail return at a time, so a caller that
 * holds the sums of a growing sample pays for the returns outside the band and no others.
 *
 * @param sorted The sample in ascending order.
 * @param sums The sums of the sample's first four powers, before any return is moved.
 */
[[nodiscard]] ORES_ANALYTICS_QUANT_EXPORT std::array<double, 4> winsorised_power_sums(
    std::span<const double> sorted, const std::array<double, 4>& sums, const clip_limits& limits);

/// The most excess kurtosis a Gram-Charlier expansion takes and stays a density.
inline constexpr double gram_charlier_most_excess_kurtosis = 4.0;

/// The skewness and excess kurtosis of a return.
struct return_shape final {
    double skewness;
    double excess_kurtosis;
};

/**
 * @brief An authored belief about a shape, and how many returns it is worth.
 *
 * A sample of n returns moves the shape from the prior by n / (n + weight).
 */
struct shape_prior final {
    return_shape shape;
    double weight;
};

/**
 * @brief The sample's shape shrunk toward the prior.
 *
 * Each moment is w * sample + (1 - w) * prior, with w = n / (n + weight). The
 * standard errors of the two moments are about sqrt(6 / n) and sqrt(24 / n) for
 * normal data, so a year of returns alone leaves both noisy.
 */
ORES_ANALYTICS_QUANT_EXPORT return_shape shrink(const return_moments& sample,
                                                const shape_prior& prior) noexcept;

/**
 * @brief The shape of an n-day return with a daily shape.
 *
 * Over independent days the skewness falls as one over sqrt(n) and the excess kurtosis as one
 * over n. Days whose variance clusters keep their shape for longer, and @p decay states how
 * much: the skewness falls as n to the power -decay / 2 and the excess kurtosis as n to the
 * power -decay. A decay of one is the independent case.
 */
ORES_ANALYTICS_QUANT_EXPORT return_shape over_days(const return_shape& daily,
                                                   double days,
                                                   double decay = 1.0) noexcept;

/**
 * @brief Whether the Gram-Charlier expansion with this shape is a density.
 *
 * The expansion 1 + skewness He3(z) / 6 + excess_kurtosis He4(z) / 24 must not be
 * negative for any z. Jondeau and Rockinger (2001, Journal of Economic Dynamics and
 * Control 25(10)) map the region: the excess kurtosis lies in [0, 4], and the
 * skewness in an interval about zero that is widest near 2.4 and closes at both ends.
 */
ORES_ANALYTICS_QUANT_EXPORT bool is_gram_charlier_density(const return_shape& shape) noexcept;

/**
 * @brief The shape held inside the Gram-Charlier region.
 *
 * The excess kurtosis is held to [0, 4], then the skewness is scaled toward zero
 * as little as keeps the expansion a density. A shape inside is returned unchanged.
 */
ORES_ANALYTICS_QUANT_EXPORT return_shape
hold_in_gram_charlier_region(const return_shape& shape) noexcept;

/**
 * @brief The annualised volatility of the last window returns: their sample stdev
 * times the square root of the periods in a year. Refused when the sample is
 * shorter than the window or the window shorter than two.
 */
ORES_ANALYTICS_QUANT_EXPORT std::expected<double, std::string>
realised_volatility(std::span<const double> returns, int window, double periods_per_year);

}

#endif
