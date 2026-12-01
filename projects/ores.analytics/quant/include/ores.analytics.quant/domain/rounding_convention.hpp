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
#ifndef ORES_ANALYTICS_QUANT_DOMAIN_ROUNDING_CONVENTION_HPP
#define ORES_ANALYTICS_QUANT_DOMAIN_ROUNDING_CONVENTION_HPP

#include "ores.analytics.quant/export.hpp"
#include <cstddef>
#include <optional>
#include <string_view>

namespace ores::analytics::quant::domain {

/**
 * @brief How a value is rounded to a number of decimal places.
 *
 * The five the reference data states as rounding types, and the same meaning
 * for each: the code is the text the catalogue holds, so a caller reads it
 * from there and never spells it again.
 */
enum class rounding_convention {
    /// Away from zero: 2.341 becomes 2.35, -2.341 becomes -2.35.
    up,
    /// Toward zero: 2.349 becomes 2.34, -2.349 becomes -2.34.
    down,
    /// Half away from zero: 2.344 becomes 2.34, 2.345 becomes 2.35.
    closest,
    /// The next lower value: -2.341 becomes -2.35.
    floor,
    /// The next higher value: 2.341 becomes 2.35.
    ceiling
};

inline constexpr std::size_t rounding_convention_count = 5;

/// The code of @p convention, as the reference data spells it.
[[nodiscard]] ORES_ANALYTICS_QUANT_EXPORT std::string_view name_of(rounding_convention convention);

/// The convention @p code names, or nothing when the catalogue holds no such type.
[[nodiscard]] ORES_ANALYTICS_QUANT_EXPORT std::optional<rounding_convention>
rounding_convention_named(std::string_view code);

/// @p value rounded to @p decimal_places by @p convention.
[[nodiscard]] ORES_ANALYTICS_QUANT_EXPORT double
round_to(double value, int decimal_places, rounding_convention convention);

}

#endif
