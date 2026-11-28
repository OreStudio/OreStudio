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
#ifndef ORES_SYNTHETIC_API_FEEDS_DERIVED_IR_VOL_HPP
#define ORES_SYNTHETIC_API_FEEDS_DERIVED_IR_VOL_HPP

#include "ores.analytics.quant/math/ir_vol_derivation.hpp"
#include "ores.analytics.quant/math/vol_derivation_kind.hpp"
#include "ores.analytics.quant/math/volatility_measurement.hpp"
#include "ores.synthetic.api/export.hpp"
#include <boost/uuid/uuid.hpp>
#include <array>
#include <cstdint>
#include <expected>
#include <optional>
#include <span>
#include <string>
#include <string_view>
#include <vector>

namespace ores::synthetic::feed {

/**
 * @file derived_ir_vol.hpp
 * @brief What a derived interest rate quote is called, before anything is computed.
 *
 * The quote's coordinates are the class's, and they come from the kind table rather than from
 * this file: a currency, an expiry, a term and a strike level. The method and the version that
 * wrote a series come from the same table, so no copy of them exists beside the derivation.
 *
 * The strike axis is the smile's own: a standardised distance from the money, in units of the
 * ATM the class measured. The level at the money is the ATM, and a wing is that ATM moved by the
 * shape at a round distance. A strike named in money would need a forward, which this source has
 * no business stating: the calibration task reads these quotes and fits its own strikes.
 */

/// The derived source's own notation: its scheme, and the field of every quote.
inline constexpr std::string_view derived_ir_id_scheme = "derived_ir_vol";
inline constexpr std::string_view derived_ir_field = "rate_nvol";

/// The interest rate derivation's declaration, as the engine states it. The source reads it
/// instead of keeping its own copy of the method, the version or the coordinates.
ORES_SYNTHETIC_API_EXPORT const ores::analytics::quant::math::vol_derivation_kind&
ir_vol_derivation();

/// The identifier a derived interest rate series records as its derivation configuration.
ORES_SYNTHETIC_API_EXPORT boost::uuids::uuid derived_ir_method_id();

/**
 * @brief The strikes a ladder quotes, as standardised distances from the money.
 *
 * Five is what a smile needs to be fitted on each side of the money, and the distances are whole
 * standard deviations so that two quotes never name the same level. The label is the level: the
 * money is =ATM=, and a wing is =+1= or =-1=.
 */
inline constexpr std::array<std::string_view, 5> derived_ir_strike_levels{
    "-2", "-1", "ATM", "+1", "+2"};

/// The standardised distance @p level states, or nothing for a level outside the ladder.
ORES_SYNTHETIC_API_EXPORT std::optional<double> derived_ir_strike_distance(std::string_view level);

/// A currency's ladder of expiries: the labels its quotes name, shortest first where the label
/// states a length, and the others in label order.
ORES_SYNTHETIC_API_EXPORT std::vector<std::string>
derived_ir_expiry_ladder(std::span<const std::string> labels);

/// One quote the derived source publishes: a currency, an expiry, a term and a strike level.
struct derived_ir_quote_id final {
    std::string ccy;
    std::string expiry;
    std::string term;
    std::string strike;

    friend bool operator==(const derived_ir_quote_id&, const derived_ir_quote_id&) = default;
};

/// The vendor id of a quote, such as USD/1Y/5Y/ATM.
ORES_SYNTHETIC_API_EXPORT std::string derived_ir_external_id(const derived_ir_quote_id& id);

/// The quote a vendor id names, or nothing for an id outside the derived source's notation.
ORES_SYNTHETIC_API_EXPORT std::optional<derived_ir_quote_id>
parse_derived_ir_external_id(std::string_view external_id);

/// The oresmd URI of a currency and term's swaption series, which holds every expiry and strike
/// of that term.
ORES_SYNTHETIC_API_EXPORT std::string derived_ir_series_uri(std::string_view ccy,
                                                            std::string_view term);

/// The oresmd URI of one quote: the series' and the quote's own coordinates.
ORES_SYNTHETIC_API_EXPORT std::string derived_ir_quote_uri(const derived_ir_quote_id& id);

}

#endif
