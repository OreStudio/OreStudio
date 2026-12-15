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
#include "ores.analytics.quant/math/normal_sabr.hpp"
#include "ores.analytics.quant/math/cap_strip.hpp"
#include <algorithm>
#include <cmath>
#include <format>

namespace ores::analytics::quant::math {

namespace {

/// The step of the grid a smile's density is read on, in standardised distance.
constexpr double smile_density_step = 0.05;

/// How far below zero a second difference of the scaled call price may fall and still be read as
/// rounding: the scaled price is of order one, so this is a few units of the last place.
constexpr double smile_density_tolerance = 1e-12;

/// How far a later total variance may fall below an earlier one and still be read as rounding.
constexpr double smile_calendar_tolerance = 1e-12;

bool sabr_shape_in_domain(normal_sabr_shape shape) {
    return shape.rho > -1.0 && shape.rho < 1.0 && shape.nu >= 0.0 && std::isfinite(shape.nu);
}

/// The call price at distance @p d, in units of the ATM volatility times the root of the expiry,
/// so the density test reads a number of order one whatever the level.
double sabr_scaled_call(double atm, double expiry_years, normal_sabr_shape shape, double d) {
    const double root = std::sqrt(expiry_years);
    const double vol = normal_sabr_vol(atm, expiry_years, shape, d);
    return bachelier_call(0.0, d * atm * root, vol * vol * expiry_years) / (atm * root);
}

}

double normal_sabr_vol(double atm,
                       double expiry_years,
                       normal_sabr_shape shape,
                       double distance) noexcept {
    const double rho = shape.rho;
    const double nu = shape.nu;
    const double pin = 1.0 + (2.0 - 3.0 * rho * rho) * nu * nu * expiry_years / 24.0;
    const double zeta = -nu * distance * std::sqrt(expiry_years) * pin;
    // zeta / x(zeta) tends to one at the money; its first order term is kept below the point where
    // the logarithm loses its digits.
    if (std::abs(zeta) < 1e-8)
        return atm * (1.0 - 0.5 * rho * zeta);
    const double x =
        std::log((std::sqrt(1.0 - 2.0 * rho * zeta + zeta * zeta) + zeta - rho) / (1.0 - rho));
    return atm * zeta / x;
}

std::expected<std::vector<double>, std::string> place_normal_sabr(double atm,
                                                                  double expiry_years,
                                                                  normal_sabr_shape shape,
                                                                  std::span<const double> ladder) {
    if (!(atm > 0.0) || !std::isfinite(atm))
        return std::unexpected(std::format("the ATM volatility {} is not positive", atm));
    if (!(expiry_years > 0.0) || !std::isfinite(expiry_years))
        return std::unexpected(std::format("the expiry {} is not positive", expiry_years));
    if (!sabr_shape_in_domain(shape))
        return std::unexpected(std::format(
            "the smile's rho {} and nu {} are outside (-1, 1) and [0, inf)", shape.rho, shape.nu));
    if (ladder.empty())
        return std::vector<double>{};

    // The grid rounds up past the ladder's outer distance, so it reads a little beyond the
    // ladder rather than short of it.
    const auto [lo, hi] = std::ranges::minmax(ladder);
    const auto steps = static_cast<int>(std::ceil((hi - lo) / smile_density_step));
    for (int i = 1; i < steps; ++i) {
        const double d = lo + i * smile_density_step;
        const double second = sabr_scaled_call(atm, expiry_years, shape, d - smile_density_step) -
                              2.0 * sabr_scaled_call(atm, expiry_years, shape, d) +
                              sabr_scaled_call(atm, expiry_years, shape, d + smile_density_step);
        if (!std::isfinite(second))
            return std::unexpected(
                std::format("the smile states no finite price at distance {:.2f}", d));
        if (second < -smile_density_tolerance)
            return std::unexpected(
                std::format("the smile's density is negative at distance {:.2f} (butterfly)", d));
    }

    std::vector<double> out;
    out.reserve(ladder.size());
    for (const double d : ladder) {
        const double vol = normal_sabr_vol(atm, expiry_years, shape, d);
        if (!(vol > 0.0) || !std::isfinite(vol))
            return std::unexpected(
                std::format("the smile states no positive volatility at distance {}", d));
        out.push_back(vol);
    }
    return out;
}

std::string calendar_breach(sabr_expiry earlier,
                            sabr_expiry later,
                            normal_sabr_shape shape,
                            std::span<const double> ladder) {
    const double early_scale = earlier.atm * std::sqrt(earlier.expiry_years);
    const double late_scale = later.atm * std::sqrt(later.expiry_years);
    for (const double d : ladder) {
        const double early = normal_sabr_vol(earlier.atm, earlier.expiry_years, shape, d);
        const double late =
            normal_sabr_vol(later.atm, later.expiry_years, shape, d * early_scale / late_scale);
        const double early_variance = early * early * earlier.expiry_years;
        const double late_variance = late * late * later.expiry_years;
        if (late_variance < early_variance * (1.0 - smile_calendar_tolerance))
            return std::format("the total variance falls from {:.6g} to {:.6g} between {:.4g}y and "
                               "{:.4g}y at the strike of distance {} (calendar)",
                               early_variance,
                               late_variance,
                               earlier.expiry_years,
                               later.expiry_years,
                               d);
    }
    return {};
}

double co_terminal_residual(double long_vol,
                            double first_vol,
                            double first_term,
                            double second_vol,
                            double second_term) noexcept {
    const double whole = first_term + second_term;
    const double first = first_vol * first_term / whole;
    const double second = second_vol * second_term / whole;
    const double upper = first + second;
    const double lower = std::abs(first - second);
    return std::max({long_vol - upper, lower - long_vol, 0.0});
}

}
