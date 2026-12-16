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
#include "ores.refdata.api/domain/calendar.hpp"
#include "ores.refdata.api/domain/calendar_name.hpp"
#include <expected>
#include <functional>
#include <map>
#include <optional>
#include <span>
#include <string>
#include <string_view>

namespace ores::ore::domain {

/**
 * @brief The calendar name map, as the reference data holds it.
 *
 * The reference data names a calendar by its platform code, which follows
 * QuantLib, and ORE reads names of its own. The map holds both directions: the
 * one name ORE reads for each calendar, from the calendar's ore_name, and the
 * calendar every name ORE accepts stands for, from the calendar names. A caller
 * loads the two lists and builds the map once per import or export, so a change
 * to either list reaches the next document with no rebuild.
 *
 * NullCalendar, the calendar that never closes, is a platform code with no
 * calendar row: the platform reserves it, and the map reads it as itself in
 * both directions.
 */
class ORES_ORE_CORE_EXPORT calendar_names final {
public:
    /**
     * @param calendars Each calendar, with the name ORE reads for it, or none.
     * @param names Each name ORE accepts, with the calendar it resolves to. A
     * name that resolves to a joint calendar, or to none, stands for no single
     * calendar and is left out.
     */
    calendar_names(std::span<const refdata::domain::calendar> calendars,
                   std::span<const refdata::domain::calendar_name> names);

    /// The name ORE reads for a platform calendar, or nothing.
    auto ore_name(std::string_view code) const -> std::optional<std::string_view>;

    /**
     * @brief The platform calendar an ORE calendar name stands for, or nothing.
     *
     * The match is by exact spelling, as ORE's parser looks a name up in its
     * map: @c GBp and @c GBP are different names.
     */
    auto platform_code(std::string_view name) const -> std::optional<std::string_view>;

    /**
     * @brief A platform calendar expression as ORE writes it.
     *
     * The platform states a calendar as one code, or as several joined by commas
     * for the calendar whose business days are those of every member. ORE reads a
     * comma join the same way, so each member becomes its ORE name and the members
     * keep their order. A member ORE reads no name for is refused, naming it,
     * because ORE would refuse the document that carries it.
     */
    auto to_ore(std::string_view expression) const -> std::expected<std::string, std::string>;

    /**
     * @brief An ORE calendar as a platform calendar expression.
     *
     * ORE states a calendar as one name, as names joined by commas, or as
     * JoinHolidays(...) or JoinBusinessDays(...) around them, and its parser reads
     * all three as one join. Each member becomes the code of the platform calendar
     * it stands for, joined by commas in the same order. A member that stands for
     * no calendar the platform defines is refused, naming it.
     */
    auto to_platform(std::string_view ore_calendar) const
        -> std::expected<std::string, std::string>;

private:
    std::map<std::string, std::string, std::less<>> ore_name_of_;
    std::map<std::string, std::string, std::less<>> code_of_;
};

}

#endif
