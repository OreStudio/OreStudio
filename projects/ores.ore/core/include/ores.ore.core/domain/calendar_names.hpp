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
#ifndef ORES_ORE_CORE_DOMAIN_CALENDAR_NAMES_HPP
#define ORES_ORE_CORE_DOMAIN_CALENDAR_NAMES_HPP

#include "ores.ore.core/export.hpp"
#include <expected>
#include <optional>
#include <string>
#include <string_view>

namespace ores::ore::domain {

/**
 * @brief The name ORE's calendar parser reads for a platform calendar.
 *
 * The reference data names a calendar by its platform code, which follows
 * QuantLib, and ORE reads names of its own. The table is generated from the
 * calendar names data, so the name is one ORE's parser registers. A code ORE
 * reads no name for, or a code the platform does not define, gives nothing.
 */
ORES_ORE_CORE_EXPORT std::optional<std::string_view> ore_calendar_name(std::string_view code);

/**
 * @brief The platform calendar an ORE calendar name stands for.
 *
 * Every name the calendar names data resolves to exactly one platform calendar
 * gives that calendar's code, whichever of ORE's names for it is used. A name
 * of a joint calendar, or of a calendar the platform does not define, gives
 * nothing.
 *
 * The match is by exact spelling, as ORE's parser looks a name up in its map:
 * @c GBp and @c GBP are different names.
 */
ORES_ORE_CORE_EXPORT std::optional<std::string_view> platform_calendar_code(std::string_view name);

/**
 * @brief A platform calendar expression as ORE writes it.
 *
 * The platform states a calendar as one code, or as several joined by commas
 * for the calendar whose business days are those of every member. ORE reads a
 * comma join the same way, so each member becomes its ORE name and the members
 * keep their order. A member ORE reads no name for is refused, naming it,
 * because ORE would refuse the document that carries it.
 */
ORES_ORE_CORE_EXPORT std::expected<std::string, std::string>
to_ore_calendar(std::string_view expression);

/**
 * @brief An ORE calendar as a platform calendar expression.
 *
 * ORE states a calendar as one name, as names joined by commas, or as
 * JoinHolidays(...) or JoinBusinessDays(...) around them, and its parser reads
 * all three as one join. Each member becomes the code of the platform calendar
 * it stands for, joined by commas in the same order. Two names of one calendar
 * give its code twice, which the join reads as that calendar once. A member that stands for
 * no calendar the platform defines is refused, naming it.
 */
ORES_ORE_CORE_EXPORT std::expected<std::string, std::string>
to_platform_calendar(std::string_view ore_calendar);

}

#endif
