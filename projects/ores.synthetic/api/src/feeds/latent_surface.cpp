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
#include "ores.synthetic.api/feeds/latent_surface.hpp"
#include <algorithm>
#include <cmath>
#include <format>

namespace ores::synthetic::feed {

namespace {

bool is_correlation(double x) noexcept {
    return std::isfinite(x) && x >= -1.0 && x <= 1.0;
}

}

std::expected<void, std::string> check_latent_surface(const latent_surface_spec& spec) {
    if (spec.underlying.empty() || spec.underlying.front().empty())
        return std::unexpected(std::string("A surface is struck against no underlying."));
    if (spec.law.expiries.empty())
        return std::unexpected(std::string("A surface has no expiry."));
    if (spec.contributors.empty())
        return std::unexpected(std::string("A surface needs at least one contributor."));
    for (std::size_t i = 0; i < spec.contributors.size(); ++i) {
        const auto& c = spec.contributors[i];
        const auto first = std::ranges::find(
            spec.contributors, c.source_name, &latent_contributor_spec::source_name);
        if (static_cast<std::size_t>(first - spec.contributors.begin()) != i)
            return std::unexpected(
                std::format("The contributor '{}' observes the surface twice.", c.source_name));
        if (const auto why =
                ores::analytics::quant::service::contributor_noise_profile_error(c.profile))
            return std::unexpected(
                std::format("Contributor '{}' cannot be applied: {}.", c.source_name, *why));
    }
    const auto& k = spec.correlation;
    if (!is_correlation(k.underlying_variance) || !is_correlation(k.underlying_skew) ||
        !is_correlation(k.neighbour))
        return std::unexpected(
            std::string("A surface's correlations must be finite numbers in [-1, 1]."));
    return {};
}

}
