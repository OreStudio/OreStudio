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
 * this program; if not, write to the Free Software Foundation, Inc., 51 Franklin
 * Street, Fifth Floor, Boston, MA 02110-1301, USA.
 */
#ifndef ORES_ORE_CORE_TESTS_CALENDAR_NAMES_FIXTURE_HPP
#define ORES_ORE_CORE_TESTS_CALENDAR_NAMES_FIXTURE_HPP

#include "ores.ore.core/domain/calendar_names.hpp"
#include "ores.refdata.api/domain/calendar.hpp"
#include "ores.refdata.api/domain/calendar_name.hpp"
#include <optional>
#include <string>
#include <utility>
#include <vector>

namespace ores::ore::tests {

/**
 * @brief Calendar rows as refdata holds them: a code, and the name ORE reads for it.
 */
inline std::vector<refdata::domain::calendar> fixture_calendars() {
    const std::vector<std::pair<std::string, std::optional<std::string>>> rows{
        {"SouthAfrica", "ZAR"},
        {"UnitedStates.Settlement", "USD"},
        {"UnitedKingdom.Settlement", "GBP"},
        {"UnitedKingdom.Exchange", "XLON"},
        {"Switzerland", "CHF"},
        {"TARGET", "TARGET"},
        {"Japan", "Japan"},
        {"France", std::nullopt},
    };
    std::vector<refdata::domain::calendar> out;
    for (const auto& [code, ore_name] : rows) {
        refdata::domain::calendar c;
        c.code = code;
        c.ore_name = ore_name;
        out.push_back(std::move(c));
    }
    return out;
}

/**
 * @brief Calendar names as refdata holds them: a name ORE accepts, and what it resolves to.
 */
inline std::vector<refdata::domain::calendar_name> fixture_names() {
    const std::vector<std::pair<std::string, std::string>> rows{
        {"ZAR", "SouthAfrica"},
        {"US", "UnitedStates.Settlement"},
        {"USD", "UnitedStates.Settlement"},
        {"US settlement", "UnitedStates.Settlement"},
        {"UK", "UnitedKingdom.Settlement"},
        {"GBP", "UnitedKingdom.Settlement"},
        {"XLON", "UnitedKingdom.Exchange"},
        {"London stock exchange", "UnitedKingdom.Exchange"},
        {"ZUB", "Switzerland"},
        {"CHF", "Switzerland"},
        {"TARGET", "TARGET"},
        {"JP", "Japan"},
        {"Japan", "Japan"},
        {"USUK", "UnitedStates.Settlement,UnitedKingdom.Settlement"},
        {"Telbor", ""},
    };
    std::vector<refdata::domain::calendar_name> out;
    for (const auto& [name, expression] : rows) {
        refdata::domain::calendar_name n;
        n.code = name;
        n.calendar_expression = expression;
        out.push_back(std::move(n));
    }
    return out;
}

/**
 * @brief The calendar name map a caller would build from the fixture rows.
 */
inline const domain::calendar_names& fixture_calendar_names() {
    static const domain::calendar_names names(fixture_calendars(), fixture_names());
    return names;
}

}

#endif
