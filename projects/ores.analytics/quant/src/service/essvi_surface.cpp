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
#include "ores.analytics.quant/service/essvi_surface.hpp"
#include <algorithm>
#include <cmath>

namespace ores::analytics::quant::service {

namespace {

/// Both butterfly conditions with the margin a held slice keeps, in psi and x = rho psi.
bool inside_butterfly(double theta, double psi, double x) noexcept {
    const double m = essvi_butterfly_margin;
    return psi + std::abs(x) <= m * 4.0 && psi * (psi + std::abs(x)) <= m * m * 4.0 * theta;
}

/// A slice from theta, psi and x = rho psi.
essvi_slice from_x(double theta, double psi, double x) noexcept {
    return {.theta = theta, .rho = psi > 0.0 ? x / psi : 0.0, .psi = psi};
}

/// The slice held alone: the floor, the bound on rho and the butterfly bounds, keeping rho.
essvi_slice hold_alone(const essvi_slice& wanted) noexcept {
    const double theta = wanted.theta;
    const double rho = std::clamp(wanted.rho, -essvi_rho_bound, essvi_rho_bound);
    const double wing = 1.0 + std::abs(rho);
    const double psi = std::min({std::max(wanted.psi, essvi_psi_floor * std::sqrt(theta)),
                                 essvi_butterfly_margin * 4.0 / wing,
                                 essvi_butterfly_margin * std::sqrt(4.0 * theta / wing)});
    return {.theta = theta, .rho = rho, .psi = psi};
}

}

double essvi_total_variance(const essvi_slice& s, double k) noexcept {
    const double phi = s.psi / s.theta;
    const double shifted = phi * k + s.rho;
    return 0.5 * s.theta *
           (1.0 + s.rho * phi * k + std::sqrt(shifted * shifted + 1.0 - s.rho * s.rho));
}

bool essvi_butterfly_free(const essvi_slice& s) noexcept {
    const double wing = 1.0 + std::abs(s.rho);
    return s.theta > 0.0 && s.psi > 0.0 && std::abs(s.rho) < 1.0 && s.psi * wing < 4.0 &&
           s.psi * s.psi * wing <= 4.0 * s.theta;
}

bool essvi_calendar_free(const essvi_slice& earlier, const essvi_slice& later) noexcept {
    constexpr double tolerance = essvi_calendar_tolerance;
    return later.theta > earlier.theta &&
           later.psi * earlier.theta <= earlier.psi * later.theta * (1.0 + tolerance) &&
           std::abs(later.rho * later.psi - earlier.rho * earlier.psi) <=
               later.psi - earlier.psi + tolerance * later.psi;
}

essvi_slice hold_essvi_slice(const essvi_slice& wanted,
                             const std::optional<essvi_slice>& earlier) noexcept {
    const auto alone = hold_alone(wanted);
    if (!earlier || !(wanted.theta > earlier->theta))
        return alone;

    const auto& e = *earlier;
    const double theta = wanted.theta;
    const double earlier_x = e.rho * e.psi;
    const double psi = std::clamp(alone.psi, e.psi, e.psi * theta / e.theta);
    const double reach = psi - e.psi;
    double x = std::clamp(alone.rho * psi, earlier_x - reach, earlier_x + reach);
    x = std::clamp(x, -essvi_rho_bound * psi, essvi_rho_bound * psi);
    if (inside_butterfly(theta, psi, x))
        return from_x(theta, psi, x);

    // The earlier slice's psi and x are free of both at the later theta, and the conditions on
    // the calendar and on rho hold along the segment to the candidate, so the largest share of
    // the move the butterfly bounds allow is found by bisection.
    double lo = 0.0;
    double hi = 1.0;
    for (int i = 0; i < 40; ++i) {
        const double mid = 0.5 * (lo + hi);
        if (inside_butterfly(theta, e.psi + mid * reach, earlier_x + mid * (x - earlier_x)))
            lo = mid;
        else
            hi = mid;
    }
    return from_x(theta, e.psi + lo * reach, earlier_x + lo * (x - earlier_x));
}

void hold_essvi_surface(std::span<essvi_expiry> expiries, expiry_ladder ladder) noexcept {
    std::optional<essvi_slice> earlier;
    for (auto& e : expiries) {
        e.slice = hold_essvi_slice(e.slice, earlier);
        if (ladder == expiry_ladder::one_underlying)
            earlier = e.slice;
    }
}

std::vector<essvi_violation> essvi_violations(const essvi_surface& surface) {
    std::vector<essvi_violation> out;
    const essvi_expiry* earlier = nullptr;
    for (const auto& e : surface.expiries) {
        if (!essvi_butterfly_free(e.slice))
            out.push_back({.kind = essvi_arbitrage_kind::butterfly, .expiry_id = e.expiry_id});
        if (surface.ladder == expiry_ladder::one_underlying && earlier &&
            !essvi_calendar_free(earlier->slice, e.slice))
            out.push_back({.kind = essvi_arbitrage_kind::calendar, .expiry_id = e.expiry_id});
        earlier = &e;
    }
    return out;
}

}
