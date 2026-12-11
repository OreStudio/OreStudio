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
#ifndef ORES_MARKETDATA_CORE_VENDOR_QUOTE_DESCRIPTION_HPP
#define ORES_MARKETDATA_CORE_VENDOR_QUOTE_DESCRIPTION_HPP

#include <string>
#include <variant>

namespace ores::marketdata::vendor {

/**
 * @brief Which side of the market a price is.
 *
 * Every provider names the side in the field of a vendor id: PX_LAST and PX_BID at Bloomberg, BID
 * and ASK at LSEG. The side is the neutral meaning of that field.
 */
enum class price_side { last, bid, ask, mid };

/**
 * @brief The spot quote of a currency pair, as a provider's id describes it.
 *
 * The pair is in the order the market quotes it, such as EUR/USD or USD/JPY. A notation that
 * cannot say which currency is the base refuses a pair that is not in market order.
 */
struct fx_spot_quote final {
    std::string base;
    std::string quote;
    price_side side = price_side::last;

    bool operator==(const fx_spot_quote&) const = default;
};

/**
 * @brief One pillar of an interest rate curve, as a provider's id describes it.
 *
 * A pillar is the quote that ends where the pillar ends, on the curve of one currency and one
 * index. It is where a curve starts and where it stops, so the two tenors are part of what the
 * quote is and not of when it is read: the start is SPOT for a pillar that starts at once, and a
 * period such as 3M for one that starts later.
 *
 * The index family is the code the refdata catalogue holds for the index, such as sofr, in its
 * own lower case. A provider that spells the family in upper case spells it so in its id, and
 * the description still holds the catalogue's spelling.
 *
 * The index tenor is the tenor of the index itself, such as 3M for a LIBOR curve, and it is empty
 * when the provider's id does not name it. A provider that quotes two curves of one currency and
 * family, which differ only in that tenor, must name it, or its ids would name two quotes.
 */
struct ir_curve_pillar final {
    std::string currency;
    std::string index_family;
    std::string instrument_code;
    std::string start_tenor;
    std::string end_tenor;
    std::string index_tenor;

    bool operator==(const ir_curve_pillar&) const = default;
};

/**
 * @brief One point of an FX volatility surface, as a provider's id describes it.
 *
 * The pair is in market order. The expiry is a tenor such as 1M or 10Y, and the strike label is
 * one of the five a broker shows: ATM, the 25 and 10 delta risk reversals (25RR, 10RR) and the
 * 25 and 10 delta butterflies (25BF, 10BF). The quote is a volatility, as the vendor states it.
 */
struct fx_option_quote final {
    std::string base;
    std::string quote;
    std::string expiry;
    std::string strike_label;

    bool operator==(const fx_option_quote&) const = default;
};

/**
 * @brief One point of a swaption volatility surface, as a provider's id describes it.
 *
 * The currency is the swap's. The expiry is the option's and the term the swap's, each a tenor
 * such as 1Y or 10Y. The strike level is ATM, or the strike's distance from the forward swap
 * rate in ATM deviations: -2, -1, +1 or +2. The quote is a normal volatility, as the vendor
 * states it.
 */
struct swaption_quote final {
    std::string currency;
    std::string expiry;
    std::string term;
    std::string strike_level;

    bool operator==(const swaption_quote&) const = default;
};

/**
 * @brief One point of a cap and floor volatility surface, as a provider's id describes it.
 *
 * The index by its ORE name, such as USD-LIBOR-1M; the cap's maturity, such as 5Y; and its
 * strike, ATM or an absolute rate as the surface's row spells it, such as 0.03.
 */
struct cap_floor_quote final {
    std::string index;
    std::string maturity;
    std::string strike;

    bool operator==(const cap_floor_quote&) const = default;
};

/**
 * @brief One fixing of an index, as a provider's id describes it.
 *
 * The item is the fixing's oresmd address, such as
 * oresmd://ir/USD?type=fixing&index=ibor&name=SOFR, which names the index by its market name.
 * A fixing is a durable fact: the value of the index on one date.
 */
struct index_fixing final {
    std::string item;

    bool operator==(const index_fixing&) const = default;
};

/**
 * @brief What a vendor id says about the quote it names, in no provider's words.
 *
 * The spot quote of a currency pair, one pillar of an interest rate curve, one point of an
 * FX volatility surface, one point of a swaption or a cap and floor volatility surface and one
 * fixing of an index are described today. Another instrument is a further alternative, and each
 * notation then reads and writes it or refuses it.
 */
using quote_description = std::variant<fx_spot_quote,
                                       ir_curve_pillar,
                                       fx_option_quote,
                                       swaption_quote,
                                       index_fixing,
                                       cap_floor_quote>;

}

#endif
