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

#ifndef ORES_MARKETDATA_CORE_SRC_VENDOR_FIXING_PUBLISHERS_HPP
#define ORES_MARKETDATA_CORE_SRC_VENDOR_FIXING_PUBLISHERS_HPP

#include <array>
#include <string_view>

namespace ores::marketdata::vendor {

/**
 * @brief One fixing publisher the catalogue installs, and the notation that writes its
 * ids.
 */
struct fixing_publisher_entry final {
    std::string_view code;
    std::string_view notation;
};

/**
 * @brief The publishers the fixing publishers' seed installs, in its order.
 *
 * Generated from marketdata_fixing_publishers_catalogue_populate.sql by
 * projects/ores.sql/utility/generate_fixing_publishers.py. Do not edit: the script
 * writes the file, and its --check mode fails when the two disagree.
 */
inline constexpr std::array<fixing_publisher_entry, 19> fixing_publishers{{
    {"wmr", "wmr_cut"},  {"iba", "setting"},
    {"emmi", "setting"}, {"hkab", "setting"},
    {"gpw", "setting"},  {"banrep", "setting"},
    {"snb", "setting"},  {"danmarks-nationalbank", "setting"},
    {"mnb", "setting"},  {"bok", "setting"},
    {"nbp", "setting"},  {"rbnz", "setting"},
    {"sarb", "setting"}, {"boi", "setting"},
    {"nifc", "setting"}, {"fbil", "setting"},
    {"tba", "setting"},  {"bist", "setting"},
    {"cme", "setting"},
}};

}

#endif
