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
#include "ores.analytics.quant/math/return_moments.hpp"
#include <boost/math/statistics/univariate_statistics.hpp>
#include <boost/math/tools/cubic_roots.hpp>
#include <algorithm>
#include <cmath>
#include <cstddef>

namespace ores::analytics::quant::math {

namespace {

/// How far below zero rounding may leave a minimum that is zero, as at the region's edge.
constexpr double density_tolerance = 1e-12;

/// The ratio of a normal sample's standard deviation to its median absolute deviation.
constexpr double normal_consistency = 1.4826;

/// The steps of the bisection that scales a skewness back into the region.
constexpr int scaling_steps = 60;

double expansion_at(const return_shape& shape, double z) noexcept {
    const double z2 = z * z;
    const double he3 = z * (z2 - 3.0);
    const double he4 = z2 * z2 - 6.0 * z2 + 3.0;
    return 1.0 + shape.skewness * he3 / 6.0 + shape.excess_kurtosis * he4 / 24.0;
}

}

std::expected<return_moments, std::string> moments_of(std::span<const double> returns) {
    if (returns.size() < 4)
        return std::unexpected("the moments of a sample need at least four returns");
    const auto n = static_cast<double>(returns.size());
    const auto [mean, m2, m3, m4] = boost::math::statistics::first_four_moments(returns);
    // A constant series leaves only rounding residue once demeaned, of the order of
    // epsilon squared times its mean squared, so a spread below a part in 10^24 of the
    // mean's square, or below 10^-30 absolutely, is no spread.
    if (!std::isfinite(m2) || !(m2 > 1e-30 + 1e-24 * mean * mean))
        return std::unexpected("the returns have no spread");
    return return_moments{.count = static_cast<int>(returns.size()),
                          .mean = mean,
                          .stdev = std::sqrt(m2 * n / (n - 1.0)),
                          .skewness = m3 / (m2 * std::sqrt(m2)),
                          .excess_kurtosis = m4 / (m2 * m2) - 3.0};
}

std::expected<return_moments, std::string> moments_from_power_sums(int count,
                                                                   double sum,
                                                                   double sum_of_squares,
                                                                   double sum_of_cubes,
                                                                   double sum_of_fourth_powers) {
    if (count < 4)
        return std::unexpected("the moments of a sample need at least four returns");
    const double n = count;
    const double mean = sum / n;
    const double m2 = sum_of_squares / n - mean * mean;
    // The test moments_of makes, on the same number: a constant sample leaves rounding residue.
    if (!std::isfinite(m2) || !(m2 > 1e-30 + 1e-24 * mean * mean))
        return std::unexpected("the returns have no spread");
    const double m3 = sum_of_cubes / n - 3.0 * mean * sum_of_squares / n + 2.0 * mean * mean * mean;
    const double m4 = sum_of_fourth_powers / n - 4.0 * mean * sum_of_cubes / n +
                      6.0 * mean * mean * sum_of_squares / n - 3.0 * mean * mean * mean * mean;
    return return_moments{.count = count,
                          .mean = mean,
                          .stdev = std::sqrt(m2 * n / (n - 1.0)),
                          .skewness = m3 / (m2 * std::sqrt(m2)),
                          .excess_kurtosis = m4 / (m2 * m2) - 3.0};
}

return_shape shrink(const return_moments& sample, const shape_prior& prior) noexcept {
    const double n = sample.count;
    const double w = prior.weight > 0.0 ? n / (n + prior.weight) : 1.0;
    return {.skewness = w * sample.skewness + (1.0 - w) * prior.shape.skewness,
            .excess_kurtosis =
                w * sample.excess_kurtosis + (1.0 - w) * prior.shape.excess_kurtosis};
}

return_shape over_days(const return_shape& daily, double days, double decay) noexcept {
    const double fall = std::pow(days, decay);
    return {.skewness = daily.skewness / std::sqrt(fall),
            .excess_kurtosis = daily.excess_kurtosis / fall};
}

std::array<double, 4> power_sums_of(std::span<const double> returns) noexcept {
    std::array<double, 4> sums{0.0, 0.0, 0.0, 0.0};
    for (const double x : returns) {
        const double x2 = x * x;
        sums[0] += x;
        sums[1] += x2;
        sums[2] += x2 * x;
        sums[3] += x2 * x2;
    }
    return sums;
}

std::optional<clip_limits> robust_limits(std::span<const double> sorted, double deviations) {
    if (sorted.empty())
        return std::nullopt;
    const std::size_t middle = sorted.size() / 2;
    const double median = sorted[middle];
    // The returns nearest the median are neighbours in the sorted sample, so the median distance
    // is the reach of the narrowest run of middle + 1 neighbours. A run that starts further right
    // reaches less far below the median and further above it, so the narrowest is where the two
    // reaches cross.
    const auto reach = [&](std::size_t first) {
        return std::max(median - sorted[first], sorted[first + middle] - median);
    };
    std::size_t low = 0;
    std::size_t high = sorted.size() - 1 - middle;
    while (low < high) {
        const std::size_t mid = low + (high - low) / 2;
        if (sorted[mid + middle] - median >= median - sorted[mid])
            high = mid;
        else
            low = mid + 1;
    }
    const double distance = low > 0 ? std::min(reach(low), reach(low - 1)) : reach(low);
    const double scale = normal_consistency * distance;
    if (!(scale > 0.0) || !std::isfinite(scale))
        return std::nullopt;
    return clip_limits{.low = median - deviations * scale, .high = median + deviations * scale};
}

std::array<double, 4> winsorised_power_sums(std::span<const double> sorted,
                                            const std::array<double, 4>& sums,
                                            const clip_limits& limits) {
    auto out = sums;
    const auto move = [&](double from, double to) {
        double was = 1.0;
        double is = 1.0;
        for (auto& sum : out) {
            was *= from;
            is *= to;
            sum += is - was;
        }
    };
    for (std::size_t i = 0; i < sorted.size() && sorted[i] < limits.low; ++i)
        move(sorted[i], limits.low);
    for (std::size_t i = sorted.size(); i > 0 && sorted[i - 1] > limits.high; --i)
        move(sorted[i - 1], limits.high);
    return out;
}

bool is_gram_charlier_density(const return_shape& shape) noexcept {
    if (!std::isfinite(shape.skewness) || !std::isfinite(shape.excess_kurtosis))
        return false;
    if (shape.excess_kurtosis < 0.0 || shape.excess_kurtosis > gram_charlier_most_excess_kurtosis)
        return false;
    const double s = shape.skewness;
    const double k = shape.excess_kurtosis;
    // With no kurtosis the expansion is a cubic, negative somewhere unless it has no skew.
    if (k == 0.0)
        return s == 0.0;
    // The expansion rises without bound both ways, so it is lowest at a real root of
    // its slope, k z^3 / 6 + s z^2 / 2 - k z / 2 - s / 2.
    for (const double z : boost::math::tools::cubic_roots(k / 6.0, s / 2.0, -k / 2.0, -s / 2.0))
        if (std::isfinite(z) && expansion_at(shape, z) < -density_tolerance)
            return false;
    return true;
}

return_shape hold_in_gram_charlier_region(const return_shape& shape) noexcept {
    if (is_gram_charlier_density(shape))
        return shape;
    const double kurtosis =
        std::isfinite(shape.excess_kurtosis) ?
            std::clamp(shape.excess_kurtosis, 0.0, gram_charlier_most_excess_kurtosis) :
            0.0;
    const double skewness = std::isfinite(shape.skewness) ? shape.skewness : 0.0;
    double inside = 0.0;
    double outside = 1.0;
    if (is_gram_charlier_density({.skewness = skewness, .excess_kurtosis = kurtosis}))
        return {.skewness = skewness, .excess_kurtosis = kurtosis};
    for (int i = 0; i < scaling_steps; ++i) {
        const double mid = 0.5 * (inside + outside);
        if (is_gram_charlier_density({.skewness = mid * skewness, .excess_kurtosis = kurtosis}))
            inside = mid;
        else
            outside = mid;
    }
    return {.skewness = inside * skewness, .excess_kurtosis = kurtosis};
}

std::expected<double, std::string>
realised_volatility(std::span<const double> returns, int window, double periods_per_year) {
    if (window < 2)
        return std::unexpected("a realised volatility needs a window of at least two returns");
    if (returns.size() < static_cast<std::size_t>(window))
        return std::unexpected("the sample is shorter than the window");
    const auto last = returns.last(static_cast<std::size_t>(window));
    return std::sqrt(boost::math::statistics::sample_variance(last) * periods_per_year);
}

}
