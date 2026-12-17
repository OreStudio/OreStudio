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
#ifndef ORES_MARKETDATA_API_DATUM_CURVE_SERIES_HPP
#define ORES_MARKETDATA_API_DATUM_CURVE_SERIES_HPP

#include "ores.marketdata.api/datum/ore_types.hpp"
#include "ores.marketdata.api/export.hpp"
#include <expected>
#include <optional>
#include <string>
#include <string_view>

namespace ores::marketdata::datum {

/**
 * @brief The address of an interest rate curve series.
 *
 * The one statement of a curve series address in C++: it fills the identity
 * fields of the datum schema's discount or zero row and the oresmd codec writes
 * them, so a field a curve's identity gains fails here before it reaches a
 * writer. The SQL function ores_marketdata_curve_series_uri_fn spells the same
 * address from the same inputs. The address names the curve and nothing about
 * its use.
 *
 * @param day_counter the day counter of a zero curve; a discount curve takes none.
 */
ORES_MARKETDATA_API_EXPORT std::expected<std::string, std::string>
curve_series_uri(std::string_view currency,
                 instrument_type type,
                 std::string_view curve_id,
                 std::optional<std::string_view> day_counter = std::nullopt);

/// The currency of a discount or a zero curve series quoted as a rate, or none
/// when @p uri is not the address of one; a zero spread is not a curve series.
ORES_MARKETDATA_API_EXPORT std::optional<std::string> curve_series_currency(std::string_view uri);

}

#endif
