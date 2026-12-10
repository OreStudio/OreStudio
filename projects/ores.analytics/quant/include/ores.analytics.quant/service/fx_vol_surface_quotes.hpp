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
#ifndef ORES_ANALYTICS_QUANT_SERVICE_FX_VOL_SURFACE_QUOTES_HPP
#define ORES_ANALYTICS_QUANT_SERVICE_FX_VOL_SURFACE_QUOTES_HPP

#include "ores.analytics.quant/export.hpp"
#include "ores.analytics.quant/math/fx_delta.hpp"
#include "ores.analytics.quant/math/fx_smile_quotes.hpp"
#include "ores.analytics.quant/service/ssvi_calibration_engine.hpp"
#include <expected>
#include <span>
#include <string>
#include <vector>

namespace ores::analytics::quant::service {

/// Where one expiry of a surface is quoted: its market and the pair's convention.
struct fx_vol_slice_market final {
    std::string expiry_id;
    math::fx_market market{};
    math::fx_quote_convention convention{};
};

/// The quotes of one expiry, as a broker quotes the pair: ATM, then a risk reversal and a
/// butterfly at each delta.
struct fx_vol_slice_quotes final {
    std::string expiry_id;
    double atm = 0.0;
    std::vector<double> risk_reversals;
    std::vector<double> butterflies;
};

/**
 * @brief The clean quotes of a surface, at the deltas given, in each expiry's convention.
 *
 * Refuses a market that names an expiry the surface does not hold, and a slice the convention
 * cannot read.
 */
[[nodiscard]] ORES_ANALYTICS_QUANT_EXPORT
    std::expected<std::vector<fx_vol_slice_quotes>, std::string>
    fx_vol_surface_quotes(const ssvi_parameters& surface,
                          std::span<const fx_vol_slice_market> markets,
                          std::span<const double> deltas);

}

#endif
