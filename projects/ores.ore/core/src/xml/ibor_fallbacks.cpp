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
#include "ores.ore.core/xml/ibor_fallbacks.hpp"
#include "ores.ore.core/domain/run_document_projection.hpp"
#include <string>
#include <string_view>

namespace ores::ore::xml {

namespace {

constexpr std::string_view parameter = "iborFallbackConfig";

constexpr std::string_view disabled =
    "<IborFallbackConfig><GlobalSettings>"
    "<EnableIborFallbacks>false</EnableIborFallbacks>"
    "<UseRfrCurveInTodaysMarket>false</UseRfrCurveInTodaysMarket>"
    "<UseRfrCurveInSimulationMarket>false</UseRfrCurveInSimulationMarket>"
    "</GlobalSettings><Fallbacks/></IborFallbackConfig>";

}

input_files with_ibor_fallbacks_disabled(const input_files& files) {
    using domain::run_document_projection;
    const auto run = files.find(std::string(run_document_file));
    if (run == files.end())
        return files;
    if (const auto named = run_document_projection::setup_file(run->second, parameter);
        named && !named->empty())
        return files;

    auto out = files;
    out[run->first] =
        run_document_projection::with_setup_file(run->second, parameter, ibor_fallback_config_file);
    out[std::string(ibor_fallback_config_file)] = std::string(disabled);
    return out;
}

}
