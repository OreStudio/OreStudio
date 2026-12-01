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
#include "ores.analytics.quant/service/fx_rate_normaliser.hpp"
#include "ores.analytics.quant/domain/derived_rate.hpp"
#include "ores.analytics.quant/domain/rate_status.hpp"
#include "ores.analytics.quant/service/rate_reciprocator.hpp"
#include <cmath>

namespace ores::analytics::quant::service {

using domain::derived_rate;
using domain::rate_status;

std::expected<normalised_fx_rate, std::string>
fx_rate_normaliser::normalise(const published_fx_rate& published,
                              const fx_rate_convention& convention) {
    if (!std::isfinite(published.rate))
        return std::unexpected("the rate of " + published.base_code + "/" + published.quote_code +
                               " is not a finite number, so it cannot be inverted");
    if (published.rate == 0.0)
        return std::unexpected("the rate of " + published.base_code + "/" + published.quote_code +
                               " is zero, so it has no reciprocal");
    if (convention.decimal_places < 0 || convention.decimal_places > max_decimal_places)
        return std::unexpected("a rate cannot be rounded to " +
                               std::to_string(convention.decimal_places) + " decimal places");

    const bool direct = published.base_code == convention.base_code &&
                        published.quote_code == convention.quote_code;
    const bool reversed = published.base_code == convention.quote_code &&
                          published.quote_code == convention.base_code;
    if (!direct && !reversed)
        return std::unexpected("the published pair " + published.base_code + "/" +
                               published.quote_code + " is neither the convention's pair " +
                               convention.base_code + "/" + convention.quote_code +
                               " nor its reverse");

    const derived_rate published_rate{.base_code = published.base_code,
                                      .quote_code = published.quote_code,
                                      .rate = published.rate,
                                      .status = rate_status::fresh};
    const auto view = rate_reciprocator::resolve(convention.base_code,
                                                 convention.quote_code,
                                                 rate_reciprocator::make_lookup({published_rate}),
                                                 true);
    if (view.status == rate_status::unavailable)
        return std::unexpected("the rate of " + convention.base_code + "/" + convention.quote_code +
                               " is unavailable");

    normalised_fx_rate out;
    out.base_code = convention.base_code;
    out.quote_code = convention.quote_code;
    // A rate the publisher states in the pair's own direction is the publisher's number and is
    // kept as stated: the places of the convention are where the platform renders a rate it
    // derived, and are not a reason to cut the digits of one it was given.
    out.rate = view.reciprocal ?
                   domain::round_to(view.rate, convention.decimal_places, convention.rounding) :
                   published.rate;
    out.decimal_places = convention.decimal_places;
    out.inverted = view.reciprocal;
    return out;
}

}
