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
#ifndef ORES_ORE_CORE_XML_SENSITIVITY_DOCUMENTS_HPP
#define ORES_ORE_CORE_XML_SENSITIVITY_DOCUMENTS_HPP

#include "ores.ore.core/export.hpp"
#include <set>
#include <string>
#include <string_view>

namespace ores::ore::xml {

/**
 * @brief A kind of market factor the sensitivity analytic can shift.
 *
 * Each names one section of ORE's SensitivityAnalysis document. Delta and gamma
 * on rates shift the discount and index curves, delta on FX the spots, and vega
 * the volatility surfaces.
 */
enum class factor_family {
    discount_curve,
    index_curve,
    fx_spot,
    fx_volatility,
    swaption_volatility,
    cap_floor_volatility,
};

/**
 * @brief What one run's sensitivity analytic shifts.
 */
struct sensitivity_targets {
    /// The factor families the report reads; every other family is left unshifted.
    std::set<factor_family> families;
    /// Whether the run reports second-order sensitivities as well.
    bool gamma = false;
};

/**
 * @brief Reads the targets a report definition states.
 *
 * The text names ORE's SensitivityAnalysis sections, separated by commas:
 * DiscountCurves, IndexCurves, FxSpots, FxVolatilities, SwaptionVolatilities
 * and CapFloorVolatilities, and Gamma for the second order. Spaces around a
 * name are ignored.
 *
 * @throws std::invalid_argument naming a word that is none of these.
 */
ORES_ORE_CORE_EXPORT sensitivity_targets parse_sensitivity_targets(std::string_view text);

/**
 * @brief The two documents the sensitivity analytic reads beyond the Setup.
 */
struct sensitivity_documents {
    /// The SensitivityAnalysis document: what is shifted, by how much, where.
    std::string sensitivity;
    /// The Simulation document: the simulation market the shifts apply to.
    std::string simulation;
};

/**
 * @brief Writes the sensitivity and simulation documents for one run.
 *
 * The simulation market holds every currency, index, swap index and surface
 * the named configuration of today's market builds, because each trade is
 * repriced on it. The sensitivity document shifts only the targeted families
 * of those objects, and of those only the ones the portfolio names: a shift
 * costs one repricing of the book per bucket, and a factor no trade names has
 * no sensitivity to report. Shifts are on fixed grids, with par conversion off:
 * a par shift needs a convention for every pillar instrument, which the run
 * does not state.
 *
 * @param todays_market The run's TodaysMarket document.
 * @param portfolio The run's Portfolio document.
 * @param configuration The today's market configuration the analytic prices on.
 * @param base_currency The currency FX spots are quoted against.
 * @param targets What the run shifts.
 * @throws std::invalid_argument when the document does not bind or lacks the
 * configuration.
 */
ORES_ORE_CORE_EXPORT sensitivity_documents
write_sensitivity_documents(std::string_view todays_market,
                            std::string_view portfolio,
                            std::string_view configuration,
                            std::string_view base_currency,
                            const sensitivity_targets& targets);

}

#endif
