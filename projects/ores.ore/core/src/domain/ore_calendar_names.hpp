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

#ifndef ORES_ORE_CORE_SRC_DOMAIN_ORE_CALENDAR_NAMES_HPP
#define ORES_ORE_CORE_SRC_DOMAIN_ORE_CALENDAR_NAMES_HPP

#include <array>
#include <string_view>

namespace ores::ore::domain {

/**
 * @brief A platform calendar and the name ORE's calendar parser reads for it.
 */
struct ore_calendar_name_entry final {
    std::string_view code;
    std::string_view ore_name;
};

/**
 * @brief The name ORE reads for each platform calendar it reads at all, in code order.
 *
 * Generated from calendar_name_resolutions.json by
 * projects/ores.sql/utility/generate_ore_calendar_names.py, which states the rule that
 * picks one name. Do not edit: the script writes the file, and its --check mode fails
 * when the two disagree. ORE reads no name for these platform calendars:
 *
 * - France: ORE's French calendar is QuantExt's, whose holidays differ from the platform's.
 * - Slovakia: ORE's calendar parser constructs no Slovak calendar.
 * - US.FOMC: ORE's calendar parser constructs no FOMC calendar.
 */
inline constexpr std::array<ore_calendar_name_entry, 58> ore_calendar_names{{
    {"Argentina", "ARS"},
    {"Australia", "Australia"},
    {"Austria", "Austria"},
    {"Botswana", "BWP"},
    {"Brazil", "BRL"},
    {"Canada.Settlement", "CAD"},
    {"Canada.TSX", "XTSE"},
    {"Chile", "CLP"},
    {"China.IB", "CN-IB"},
    {"China.SSE", "CNY"},
    {"CzechRepublic", "CZK"},
    {"Denmark", "Denmark"},
    {"Finland", "FI"},
    {"Germany.Eurex", "ECAG"},
    {"Germany.Euwax", "EUWA"},
    {"Germany.FrankfurtStockExchange", "XFRA"},
    {"Germany.Settlement", "DE"},
    {"Germany.Xetra", "XETR"},
    {"HongKong", "HKD"},
    {"Hungary", "HUF"},
    {"Iceland", "ISK"},
    {"India", "INR"},
    // Takes another calendar's name. QuantLib constructs the BEJ, JSX and IDX markets from one
    // implementation.
    {"Indonesia.BEJ", "IDR"},
    {"Indonesia.IDX", "IDR"},
    {"Indonesia.JSX", "XJKT"},
    // Takes another calendar's name. ORE constructs Israel only as the TASE calendar.
    {"Israel.Settlement", "ILS"},
    {"Israel.TASE", "ILS"},
    {"Italy", "IT"},
    {"Japan", "Japan"},
    {"Mexico", "MXN"},
    {"NewZealand", "NZD"},
    {"Norway", "Norway"},
    {"Poland", "PLN"},
    {"Romania", "RON"},
    {"Russia", "RUB"},
    {"SaudiArabia", "SAR"},
    {"Singapore", "SGD"},
    {"SouthAfrica", "ZAR"},
    {"SouthKorea.KRX", "XKRX"},
    {"SouthKorea.Settlement", "KRW"},
    {"Sweden", "Sweden"},
    {"Switzerland", "Switzerland"},
    {"TARGET", "TARGET"},
    {"Taiwan", "TWD"},
    {"Thailand", "THB"},
    {"Turkey", "TRY"},
    {"Ukraine", "UAH"},
    {"UnitedKingdom.Exchange", "XLON"},
    {"UnitedKingdom.Metals", "XLME"},
    {"UnitedKingdom.Settlement", "GBP"},
    {"UnitedStates.FederalReserve", "US-FED"},
    {"UnitedStates.GovernmentBond", "US-GOV"},
    {"UnitedStates.LiborImpact", "US with Libor impact"},
    {"UnitedStates.NERC", "US-NERC"},
    {"UnitedStates.NYSE", "XNYS"},
    {"UnitedStates.SOFR", "US-SOFR"},
    {"UnitedStates.Settlement", "USD"},
    {"WeekendsOnly", "WeekendsOnly"},
}};

}

#endif
