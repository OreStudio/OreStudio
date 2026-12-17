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
#include "ores.analytics.quant/math/volatility_measurement.hpp"
#include <boost/math/statistics/univariate_statistics.hpp>
#include <algorithm>
#include <cmath>
#include <format>
#include <optional>
#include <vector>

namespace ores::analytics::quant::math {

bool reads_as_observation(double level, volatility_transform transform) noexcept {
    if (!std::isfinite(level))
        return false;
    return transform == volatility_transform::difference || level > 0.0;
}

double return_of(double value, double previous, volatility_transform transform) noexcept {
    return transform == volatility_transform::log_return ? std::log(value) - std::log(previous) :
                                                           value - previous;
}

dated_returns returns_of(std::span<const dated_level> levels, volatility_transform transform) {
    dated_returns out;
    std::optional<dated_level> previous;
    for (const auto& level : levels) {
        if (!reads_as_observation(level.level, transform))
            continue;
        if (previous) {
            out.returns.push_back(return_of(level.level, previous->level, transform));
            out.dates.push_back(level.date);
        }
        previous = level;
    }
    return out;
}

std::expected<void, std::string> validate_settings(const measurement_settings& settings) {
    if (!(settings.periods_per_year > 0.0) || !std::isfinite(settings.periods_per_year))
        return std::unexpected("the periods in a year must be positive and finite");
    if (!(settings.risk_premium > 0.0) || !std::isfinite(settings.risk_premium))
        return std::unexpected("the volatility risk premium must be positive and finite");
    return {};
}

double level_of_variance(double variance, const measurement_settings& settings) noexcept {
    return risk_neutral_level(std::sqrt(variance * settings.periods_per_year), settings);
}

double risk_neutral_level(double physical_level, const measurement_settings& settings) noexcept {
    return physical_level * settings.risk_premium;
}

int measurement_window(double years, const measurement_settings& settings) {
    // A level is a sample variance, which needs two returns whatever the settings say.
    return std::max({2,
                     settings.minimum_window,
                     static_cast<int>(std::lround(years * settings.periods_per_year))});
}

std::expected<series_measurement, std::string>
measure_series(std::span<const double> returns, const measurement_settings& settings) {
    const auto moments = moments_of(returns);
    if (!moments)
        return std::unexpected(moments.error());
    if (!settings.shape_clip)
        return series_measurement{.moments = *moments, .shape = shrink(*moments, settings.prior)};

    std::vector<double> sorted(returns.begin(), returns.end());
    std::ranges::sort(sorted);
    const auto limits = robust_limits(sorted, *settings.shape_clip);
    if (!limits)
        return series_measurement{.moments = *moments, .shape = shrink(*moments, settings.prior)};
    const auto sums = winsorised_power_sums(sorted, power_sums_of(returns), *limits);
    const auto clipped = moments_from_power_sums(
        static_cast<int>(returns.size()), sums[0], sums[1], sums[2], sums[3]);
    if (!clipped)
        return std::unexpected(clipped.error());
    return series_measurement{.moments = *moments, .shape = shrink(*clipped, settings.prior)};
}

pillar_reach reach_of(std::span<const double> pillar_years,
                      std::size_t returns,
                      const measurement_settings& settings) {
    pillar_reach out;
    for (std::size_t i = 0; i < pillar_years.size(); ++i) {
        const int needs = measurement_window(pillar_years[i], settings);
        if (static_cast<std::size_t>(needs) <= returns)
            out.reached.push_back(i);
        else
            out.unreached.emplace_back(i, needs);
    }
    return out;
}

std::expected<pillar_measurement, std::string> measure_pillar(
    std::span<const double> returns, double years, const measurement_settings& settings) {
    const auto valid = validate_settings(settings);
    if (!valid)
        return std::unexpected(valid.error());
    if (!(years > 0.0) || !(years <= maximum_pillar_years))
        return std::unexpected(std::format("the pillar must be positive and at most {} years",
                                           static_cast<int>(maximum_pillar_years)));
    const int window = measurement_window(years, settings);
    if (returns.size() < static_cast<std::size_t>(window))
        return std::unexpected("the sample is shorter than the window");
    const double variance =
        boost::math::statistics::sample_variance(returns.last(static_cast<std::size_t>(window)));
    return pillar_measurement{.window = window, .level = level_of_variance(variance, settings)};
}

}
