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
#ifndef ORES_SYNTHETIC_API_FEEDS_LATENT_LAW_HPP
#define ORES_SYNTHETIC_API_FEEDS_LATENT_LAW_HPP

#include "ores.analytics.quant/domain/volatility_state.hpp"
#include "ores.analytics.quant/service/essvi_surface.hpp"
#include "ores.analytics.quant/service/latent_surface_start.hpp"
#include "ores.synthetic.api/export.hpp"
#include "ores.synthetic.api/feeds/latent_checks.hpp"
#include "ores.synthetic.api/messaging/latent_market_protocol.hpp"
#include <span>
#include <string>
#include <vector>

namespace ores::synthetic::feed {

/**
 * @brief One law a latent object follows and the surface that follows it.
 *
 * An FX surface follows one law. A swaption surface follows one for each swap tenor, and names
 * each by its tenor, so the expiries of every law can sit in one list.
 */
struct latent_law_part final {
    /// Put before each expiry's name, with a space: empty for a surface that follows one law.
    std::string name;
    const ores::analytics::quant::service::surface_law* law = nullptr;
    const ores::analytics::quant::service::essvi_surface* surface = nullptr;
};

/**
 * @brief How the laws of an object read the state it last followed, as the wire states it: the
 * state's factors, each expiry's reading with the slice the surface quotes now, and every setting
 * the laws read with whether its bound acted on any of them.
 */
[[nodiscard]] ORES_SYNTHETIC_API_EXPORT messaging::latent_law
latent_law_of(const ores::analytics::quant::domain::volatility_state& state,
              std::span<const latent_law_part> parts,
              const std::string& underlying);

/**
 * @brief The law's numbers to keep over time, per expiry: its ATM volatility, skew and curvature,
 * and the gap of the quoted ATM volatility from the law's, each under law_value_prefix.
 */
[[nodiscard]] ORES_SYNTHETIC_API_EXPORT std::vector<latent_value>
latent_law_values(const messaging::latent_law& law);

}

#endif
