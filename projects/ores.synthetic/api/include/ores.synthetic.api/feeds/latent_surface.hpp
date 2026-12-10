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
#ifndef ORES_SYNTHETIC_API_FEEDS_LATENT_SURFACE_HPP
#define ORES_SYNTHETIC_API_FEEDS_LATENT_SURFACE_HPP

#include "ores.analytics.quant/math/rng_stream.hpp"
#include "ores.analytics.quant/service/essvi_surface.hpp"
#include "ores.analytics.quant/service/latent_surface_generator.hpp"
#include "ores.synthetic.api/export.hpp"
#include <expected>
#include <string>
#include <vector>

namespace ores::synthetic::feed {

/// One contributor of a surface: who it is, how noisy it is, and where its noise comes from.
struct latent_contributor_spec final {
    /// What a reader attributes the quotes to, such as the party's short name.
    std::string source_name;
    ores::analytics::quant::service::contributor_noise_profile profile;
    ores::analytics::quant::math::rng_stream stream;
};

/**
 * @brief How a surface's shocks load on its underlying's, which the latent market applies.
 *
 * The latent market hands each driver a standard normal correlated with the underlying's, so
 * the surface's own matrix stays the identity and the correlation is applied once. The underlying's
 * correlation with the forward variances is not stated: the levels follow the underlying's
 * volatility state, which carries it, and each forward variance's deviation around its level is
 * independent of the underlying.
 */
struct latent_surface_correlation final {
    /// The correlation of the underlying with the skew driver.
    double underlying_skew = 0.0;
    /// The correlation of neighbouring forward variances.
    double neighbour = 0.0;
};

/**
 * @brief A latent volatility surface, stated in the six parts every asset class fills.
 *
 * The pattern is the one the market data generator's architecture states: a surface is
 * struck against an underlying, starts from and reverts to the surface that underlying's
 * physical law gives, moves by its state processes, is parameterised as an eSSVI slice per expiry,
 * correlates its shocks with its underlying's, and is observed by contributors. An asset
 * class fills the parts and keeps only its quoting: which points it quotes and in which
 * convention. A class that needs a part the contract lacks extends the contract.
 */
struct latent_surface_spec final {
    /**
     * @brief The underlying: the feeds whose values strike the surface, by their source names.
     *
     * The first is the anchor, whose shocks the surface's correlate with and whose volatility
     * the surface follows. The rest are what else the strike reads, such as the two curves a
     * forward is the ratio of.
     */
    std::vector<std::string> underlying;
    /**
     * @brief The physical law: the surface the underlying's law gives.
     *
     * Where the state starts, and its levels and shape targets until the surface follows its
     * underlying's state. It is stated in the smile parameterisation, an eSSVI slice per expiry,
     * so it is also that part.
     */
    ores::analytics::quant::service::essvi_surface law;
    /// The state processes: how the forward variances, the skew and the curvature move.
    ores::analytics::quant::service::latent_surface_dynamics state;
    /// The correlation of the surface's shocks with its anchor's.
    latent_surface_correlation correlation;
    /// The contributors who observe the surface, each with its own noise.
    std::vector<latent_contributor_spec> contributors;
};

/**
 * @brief Why a contract cannot describe a surface, or nothing when it can.
 *
 * Refuses a surface with no underlying, no expiry or no contributor, a contributor named
 * twice or whose noise cannot be applied, and a correlation that is not a finite number in
 * [-1, 1]. The generator refuses what it refuses of the law and the state.
 */
[[nodiscard]] ORES_SYNTHETIC_API_EXPORT std::expected<void, std::string>
check_latent_surface(const latent_surface_spec& spec);

}

#endif
