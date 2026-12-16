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
#ifndef ORES_ORE_CORE_DOMAIN_CALENDAR_FIELDS_HPP
#define ORES_ORE_CORE_DOMAIN_CALENDAR_FIELDS_HPP

#include "ores.ore.core/domain/calendar_names.hpp"
#include "ores.ore.core/export.hpp"
#include <optional>
#include <span>
#include <stdexcept>
#include <string>
#include <string_view>
#include <vector>

namespace ores::ore::domain {

/**
 * @brief A calendar that does not cross the ORE boundary.
 *
 * Read from ORE, it names a calendar the platform does not define; written to
 * ORE, it names a platform calendar ORE reads no name for. The message names
 * the element and the calendar. The projection that meets it refuses the one
 * item that carries the calendar, a convention or a trade, and goes on with
 * the rest of the document.
 */
class ORES_ORE_CORE_EXPORT calendar_refused : public std::runtime_error {
public:
    using std::runtime_error::runtime_error;
};

/**
 * @brief The platform calendar expression for a calendar ORE states in
 * @p element.
 *
 * An empty text names no calendar: it stays empty, and the optional overload
 * gives no value, so a nullable column holds null rather than an empty code. The text is a
 * std::string, not a view, because a view and an optional are both one
 * conversion away from a std::string, and the overloads would tie. The
 * names are the map the record was read with.
 *
 * @throws calendar_refused when a member stands for no platform calendar.
 */
ORES_ORE_CORE_EXPORT std::string
platform_calendar(const calendar_names& names, const std::string& ore, std::string_view element);

ORES_ORE_CORE_EXPORT std::optional<std::string> platform_calendar(
    const calendar_names& names, const std::optional<std::string>& ore, std::string_view element);

/**
 * @brief The calendar ORE reads for a platform calendar expression it is to
 * state in @p element.
 *
 * An empty expression names no calendar and stays empty. The names are
 * the map the record is written with.
 *
 * @throws calendar_refused when ORE reads no name for a member.
 */
ORES_ORE_CORE_EXPORT std::string
ore_calendar(const calendar_names& names, const std::string& expression, std::string_view element);

ORES_ORE_CORE_EXPORT std::optional<std::string>
ore_calendar(const calendar_names& names,
             const std::optional<std::string>& expression,
             std::string_view element);

/**
 * @brief The member codes of a platform calendar expression, in its order.
 */
ORES_ORE_CORE_EXPORT std::vector<std::string> calendar_members(std::string_view expression);

/**
 * @brief The platform calendar expression joining @p members, in their order.
 */
ORES_ORE_CORE_EXPORT std::string calendar_expression(std::span<const std::string> members);

}

#endif
