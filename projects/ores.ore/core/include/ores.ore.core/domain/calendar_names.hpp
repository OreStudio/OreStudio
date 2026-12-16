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
#include <optional>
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

}

#endif
