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
#include "ores.analytics.quant/domain/rounding_convention.hpp"
#include <array>
#include <cmath>

namespace ores::analytics::quant::domain {

namespace {

struct convention_name final {
    rounding_convention convention;
    std::string_view code;
};

constexpr std::array<convention_name, rounding_convention_count> convention_names{{
    {rounding_convention::up, "Up"},
    {rounding_convention::down, "Down"},
    {rounding_convention::closest, "Closest"},
    {rounding_convention::floor, "Floor"},
    {rounding_convention::ceiling, "Ceiling"},
}};

}

std::string_view name_of(rounding_convention convention) {
    for (const auto& named : convention_names)
        if (named.convention == convention)
            return named.code;
    return {};
}

std::optional<rounding_convention> rounding_convention_named(std::string_view code) {
    for (const auto& named : convention_names)
        if (named.code == code)
            return named.convention;
    return std::nullopt;
}

double round_to(double value, int decimal_places, rounding_convention convention) {
    if (!std::isfinite(value) || value == 0.0 || decimal_places < 0)
        return value;
    const double scale = std::pow(10.0, decimal_places);
    const double scaled = value * scale;
    double rounded{};
    switch (convention) {
        case rounding_convention::up:
            rounded = scaled < 0.0 ? std::floor(scaled) : std::ceil(scaled);
            break;
        case rounding_convention::down:
            rounded = std::trunc(scaled);
            break;
        case rounding_convention::closest:
            rounded = std::round(scaled);
            break;
        case rounding_convention::floor:
            rounded = std::floor(scaled);
            break;
        case rounding_convention::ceiling:
            rounded = std::ceil(scaled);
            break;
    }
    return rounded / scale;
}

}
