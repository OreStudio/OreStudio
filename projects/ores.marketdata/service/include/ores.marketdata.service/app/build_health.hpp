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
#ifndef ORES_MARKETDATA_SERVICE_APP_BUILD_HEALTH_HPP
#define ORES_MARKETDATA_SERVICE_APP_BUILD_HEALTH_HPP

#include "ores.marketdata.api/messaging/fx_vol_surface_operation_protocol.hpp"
#include "ores.marketdata.api/messaging/ir_vol_surface_operation_protocol.hpp"
#include "ores.marketdata.service/export.hpp"
#include <span>
#include <string>
#include <string_view>
#include <vector>

namespace ores::marketdata::service::app {

/**
 * @brief How far a person can trust one measure of a build, or the build.
 *
 * The order is the order of concern, so the worst of two grades is the greater.
 */
enum class health_grade { green, amber, red };

/**
 * @brief Which side of its limit a measure must stay on.
 */
enum class measure_sense { at_most, at_least };

/**
 * @brief One thing a build measures of itself.
 *
 * A measure is a number against a limit. The grade is stated with it and not
 * left to the reader, because what a breach means differs by measure: a fit
 * beyond its tolerance is a doubt, and an arbitrage is a fault.
 */
struct build_measure final {
    /// The stable name of the measure, such as fit_error_worst.
    std::string code;
    double value{};
    double limit{};
    measure_sense sense{measure_sense::at_most};
    /// What the value counts or is measured in, such as volatility or pillars.
    std::string unit;
    health_grade grade{health_grade::green};
    /// The points of the object the measure names, empty for a green measure.
    std::vector<std::string> where;

    friend bool operator==(const build_measure&, const build_measure&) = default;
};

/**
 * @brief The measures of one build, and the worst grade among them.
 */
struct build_health final {
    health_grade grade{health_grade::green};
    std::vector<build_measure> measures;

    friend bool operator==(const build_health&, const build_health&) = default;
};

/**
 * @brief The word a grade is stated with: green, amber or red.
 */
ORES_MARKETDATA_SERVICE_EXPORT std::string_view to_string(health_grade grade);

/**
 * @brief The health of an FX volatility surface, from what its calibration states.
 *
 * A pillar beyond the tolerance, a pillar no contributor quoted and a search
 * that did not converge are doubts, and grade amber. An arbitrage is a fault of
 * the surface and grades red: a butterfly and a calendar arbitrage each have a
 * measure, and a violation of any other kind is counted under a third, so no
 * violation is read as none.
 *
 * The worst error is graded against the tolerance, and the pillars within
 * tolerance are counted from the flag of each pillar. The caller states both
 * from one fit; where they disagree, the worst error names no pillar.
 *
 * @param converged Whether the search stopped within its tolerance.
 * @param max_abs_error The largest absolute error of a pillar, in volatility.
 * @param tolerance The error beyond which a pillar is flagged.
 */
ORES_MARKETDATA_SERVICE_EXPORT build_health
fx_vol_surface_health(bool converged,
                      double max_abs_error,
                      double tolerance,
                      std::span<const messaging::fx_vol_pillar_fit> pillars,
                      std::span<const messaging::fx_vol_violation> violations,
                      std::span<const messaging::fx_vol_missing_pillar> missing);

/**
 * @brief The health of an interest rate volatility surface, from what its
 * calibration states.
 *
 * A cell beyond the tolerance and a cell that lacks a strike level are doubts,
 * and grade amber. A violation is a fault of the surface, and grades red.
 *
 * @param max_cell_error The largest error of a cell, in volatility.
 * @param tolerance The error beyond which a cell is flagged.
 */
ORES_MARKETDATA_SERVICE_EXPORT build_health
ir_vol_surface_health(double max_cell_error,
                      double tolerance,
                      std::span<const messaging::ir_vol_cell_fit> cells,
                      std::span<const messaging::ir_vol_violation> violations,
                      std::span<const messaging::ir_vol_missing_cell> missing);

}

#endif
