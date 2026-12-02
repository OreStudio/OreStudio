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
#ifndef ORES_ANALYTICS_QUANT_SERVICE_FX_RATE_NORMALISER_HPP
#define ORES_ANALYTICS_QUANT_SERVICE_FX_RATE_NORMALISER_HPP

#include "ores.analytics.quant/domain/rounding_convention.hpp"
#include "ores.analytics.quant/export.hpp"
#include <expected>
#include <string>

namespace ores::analytics::quant::service {

/**
 * @brief One rate an FX publisher stated, in the direction the publisher
 * states it: the units of @c quote_code that one @c base_code bought.
 */
struct published_fx_rate final {
    std::string base_code;
    std::string quote_code;
    double rate{};
};

/**
 * @brief How the market quotes a pair, and how its rates are rounded.
 *
 * The caller supplies it: which direction a pair is quoted in, and the
 * precision and method its rates are rounded to, belong to the reference data
 * and not to the arithmetic. @c decimal_places is the place count of the rate
 * itself, so 2 states a rate such as 12987.01.
 */
struct fx_rate_convention final {
    std::string base_code;
    std::string quote_code;
    domain::rounding_convention rounding{domain::rounding_convention::closest};
    int decimal_places{};
};

/// A rate in the pair's own direction, rounded as the convention states.
struct normalised_fx_rate final {
    std::string base_code;
    std::string quote_code;
    double rate{};
    /**
     * @brief The places the pair states, which a writer renders @c rate with.
     *
     * A derived rate is rounded to them. A rate the publisher states in the pair's own direction
     * keeps its own digits, and these are the places the item would state it to if it were derived.
     */
    int decimal_places{};
    /// Whether the publisher stated the pair the other way round.
    bool inverted{};
};

/**
 * @brief Puts a published FX rate in the direction the market quotes the pair.
 *
 * A publisher states the pair in a direction of its own, and two central banks
 * may state one pair in opposite directions. The market's direction is part of
 * the pair's identity, so a rate stated the other way is the pair's reciprocal
 * and not the pair's rate, and it is inverted here.
 *
 * The reciprocal is the one @c rate_reciprocator already returns for the
 * cross-rates matrix, so one inversion serves the whole platform. It is then
 * rounded by the convention: an inversion turns an exact published number into
 * a repeating one, so the place it is cut at has to be a stated rule and not
 * whatever the arithmetic happens to hold.
 *
 * A published rate that is zero, not finite, or of a pair that is neither the
 * convention's pair nor its reverse is refused rather than guessed at.
 */
class ORES_ANALYTICS_QUANT_EXPORT fx_rate_normaliser final {
public:
    /// The greatest number of places a rate may be rounded to.
    static constexpr int max_decimal_places = 12;

    static std::expected<normalised_fx_rate, std::string>
    normalise(const published_fx_rate& published, const fx_rate_convention& convention);
};

}

#endif
