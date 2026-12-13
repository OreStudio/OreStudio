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
#include "ores.marketdata.service/app/ir_vol_surface_grid.hpp"
#include "ores.marketdata.service/app/ir_vol_surface_calibration_fit.hpp"
#include <algorithm>
#include <map>
#include <stdexcept>

namespace ores::marketdata::service::app {

namespace {

std::optional<std::size_t> index_of(const std::vector<std::string>& axis,
                                    const std::string& value) {
    const auto found = std::ranges::find(axis, value);
    if (found == axis.end())
        return std::nullopt;
    return static_cast<std::size_t>(found - axis.begin());
}

}

std::expected<ir_vol_grid, std::string>
ir_vol_surface_grid_of(std::vector<ir_vol_grid_point> points,
                       std::string_view expiries,
                       std::string_view terms,
                       std::string_view levels,
                       const std::string& expiry,
                       const std::string& term,
                       std::string_view smile_model) {
    const auto expiry_axis = tenor_ladder_from(expiries, "expiry");
    if (!expiry_axis)
        return std::unexpected(expiry_axis.error());
    const auto term_axis = tenor_ladder_from(terms, "term");
    if (!term_axis)
        return std::unexpected(term_axis.error());
    const auto level_axis =
        smile_model == "pass_through" ? cap_strike_ladder_from(levels) : strike_ladder_from(levels);
    if (!level_axis)
        return std::unexpected(level_axis.error());

    ir_vol_grid out;
    out.expiries = expiry_axis->labels;
    out.terms = term_axis->labels;
    out.levels = level_axis->labels;

    if (!expiry.empty() && !index_of(out.expiries, expiry))
        return std::unexpected("the surface holds no expiry " + expiry + ".");
    if (!term.empty() && !index_of(out.terms, term))
        return std::unexpected("the surface holds no term " + term + ".");

    struct ordered final {
        std::size_t expiry;
        std::size_t term;
        std::size_t level;
        double volatility;
    };
    std::vector<ordered> kept;
    for (const auto& point : points) {
        const auto e = index_of(out.expiries, point.expiry);
        const auto t = index_of(out.terms, point.term);
        const auto l = index_of(out.levels, point.level);
        if (!e || !t || !l)
            return std::unexpected("the point " + point.expiry + " " + point.term + " " +
                                   point.level + " is not on the blueprint's grid.");
        if (!expiry.empty() && point.expiry != expiry)
            continue;
        if (!term.empty() && point.term != term)
            continue;
        kept.push_back({*e, *t, *l, point.volatility});
    }
    if (kept.empty())
        return std::unexpected("the surface holds no point of the slice asked for.");
    std::ranges::sort(kept, [](const auto& a, const auto& b) {
        if (a.expiry != b.expiry)
            return a.expiry < b.expiry;
        if (a.term != b.term)
            return a.term < b.term;
        return a.level < b.level;
    });

    for (const auto& point : kept)
        out.points.push_back({.expiry = out.expiries[point.expiry],
                              .term = out.terms[point.term],
                              .level = out.levels[point.level],
                              .volatility = point.volatility});

    // The axes are the blueprint's, and a slice names the values it holds: an
    // expiry slice holds every term, and every strike level of each. The
    // points are named from the whole axes first, because an index in a point
    // is a position on the blueprint's grid, not on the narrowed one.
    if (!expiry.empty())
        out.expiries = {expiry};
    if (!term.empty())
        out.terms = {term};
    return out;
}

}
