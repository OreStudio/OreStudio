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
#include "ores.analytics.quant/service/cap_floor_law.hpp"
#include <algorithm>
#include <cmath>
#include <optional>

namespace ores::analytics::quant::service {

essvi_slice caplet_slice_of(const essvi_slice& tenor,
                            const essvi_slice& tenor_law,
                            const essvi_slice& caplet_law) noexcept {
    const auto curvature = [](const essvi_slice& s) {
        return s.psi / std::sqrt(s.theta);
    };
    const double theta = caplet_law.theta * tenor.theta / tenor_law.theta;
    const double rho =
        std::clamp(caplet_law.rho + tenor.rho - tenor_law.rho, -essvi_rho_bound, essvi_rho_bound);
    const double psi =
        std::max(curvature(caplet_law) + curvature(tenor) - curvature(tenor_law), essvi_psi_floor) *
        std::sqrt(theta);
    return hold_essvi_slice({.theta = theta, .rho = rho, .psi = psi}, std::nullopt);
}

}
