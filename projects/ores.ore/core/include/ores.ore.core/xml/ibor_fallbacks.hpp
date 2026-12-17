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
#ifndef ORES_ORE_CORE_XML_IBOR_FALLBACKS_HPP
#define ORES_ORE_CORE_XML_IBOR_FALLBACKS_HPP

#include "ores.ore.core/export.hpp"
#include "ores.ore.core/xml/run_package.hpp"
#include <string_view>

/**
 * @file ibor_fallbacks.hpp
 * @brief The IBOR fallbacks a run prices with: none.
 *
 * ORE replaces an IBOR fixing after its cessation date with the compounded
 * overnight rate unless the run says otherwise. The platform publishes curves
 * and fixings for the IBORs its trades name, so in the market a run prices on
 * an IBOR has not ceased, and a run states that by disabling the fallbacks.
 */
namespace ores::ore::xml {

/**
 * @brief The file the fallback configuration is laid out as.
 */
inline constexpr std::string_view ibor_fallback_config_file = "iborfallbackconfig.xml";

/**
 * @brief The input files, with a fallback configuration that disables the IBOR
 * fallbacks named in the run document, unless the run document already names
 * one. Files without a run document are returned unchanged.
 */
ORES_ORE_CORE_EXPORT input_files with_ibor_fallbacks_disabled(const input_files& files);

}

#endif
