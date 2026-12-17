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
#ifndef ORES_TRADING_API_TESTS_CONVENTION_MEMBERS_HPP_
#define ORES_TRADING_API_TESTS_CONVENTION_MEMBERS_HPP_

#include "ores.refdata.api/domain/ibor_index_convention.hpp"
#include "ores.refdata.api/domain/ibor_index_convention_fixing_calendar.hpp"
#include "ores.refdata.api/domain/swap_convention.hpp"
#include "ores.refdata.api/domain/swap_convention_fixed_calendar.hpp"
#include <string>
#include <utility>

/// One member of an IBOR index convention's fixing calendar.
inline ores::refdata::domain::ibor_index_convention_fixing_calendar
fixing_member(const ores::refdata::domain::ibor_index_convention& c, std::string code) {
    ores::refdata::domain::ibor_index_convention_fixing_calendar m;
    m.id = c.id + "|" + code;
    m.convention_id = c.id;
    m.calendar_code = std::move(code);
    return m;
}

/// One member of a swap convention's fixed calendar.
inline ores::refdata::domain::swap_convention_fixed_calendar
fixed_member(const ores::refdata::domain::swap_convention& c, std::string code) {
    ores::refdata::domain::swap_convention_fixed_calendar m;
    m.id = c.id + "|" + code;
    m.convention_id = c.id;
    m.calendar_code = std::move(code);
    return m;
}

#endif
