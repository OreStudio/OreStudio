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
#include "ores.analytics.quant/service/fx_vol_surface_quotes.hpp"
#include <algorithm>
#include <cmath>
#include <format>

namespace ores::analytics::quant::service {

std::expected<std::vector<fx_vol_slice_quotes>, std::string>
fx_vol_surface_quotes(const essvi_surface& surface,
                      std::span<const fx_vol_slice_market> markets,
                      std::span<const double> deltas) {
    std::vector<fx_vol_slice_quotes> out;
    out.reserve(markets.size());
    std::vector<math::fx_wing_reading> wings(deltas.size());
    for (const auto& m : markets) {
        const auto expiry =
            std::ranges::find(surface.expiries, m.expiry_id, &essvi_expiry::expiry_id);
        if (expiry == surface.expiries.end())
            return std::unexpected(std::format("The surface has no expiry {}.", m.expiry_id));
        const auto& slice = expiry->slice;
        const double theta = slice.theta;
        const double years = expiry->years;
        const auto smile = [&](double k) {
            return std::sqrt(essvi_total_variance(slice, k) / years);
        };
        const auto atm = math::read_smile(
            smile, std::sqrt(theta / years), years, m.market, m.convention, deltas, wings);
        if (!atm)
            return std::unexpected(std::format("Expiry {}: {}", m.expiry_id, atm.error()));
        fx_vol_slice_quotes q;
        q.expiry_id = m.expiry_id;
        q.atm = atm->volatility;
        for (const auto& w : wings) {
            q.risk_reversals.push_back(w.risk_reversal);
            q.butterflies.push_back(w.butterfly);
        }
        out.push_back(std::move(q));
    }
    return out;
}

}
