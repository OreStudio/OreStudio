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
#include "ores.marketdata.service/app/build_health.hpp"
#include <algorithm>
#include <utility>

namespace ores::marketdata::service::app {

namespace {

constexpr std::string_view volatility_unit = "volatility";

build_measure measured(std::string code,
                       double value,
                       double limit,
                       measure_sense sense,
                       std::string_view unit,
                       health_grade breach,
                       std::vector<std::string> where) {
    const bool held = sense == measure_sense::at_most ? value <= limit : value >= limit;
    return {.code = std::move(code),
            .value = value,
            .limit = limit,
            .sense = sense,
            .unit = std::string(unit),
            .grade = held ? health_grade::green : breach,
            .where = held ? std::vector<std::string>{} : std::move(where)};
}

build_measure at_most(std::string code,
                      double value,
                      double limit,
                      std::string_view unit,
                      health_grade breach,
                      std::vector<std::string> where) {
    return measured(
        std::move(code), value, limit, measure_sense::at_most, unit, breach, std::move(where));
}

build_measure at_least(std::string code,
                       double value,
                       double limit,
                       std::string_view unit,
                       health_grade breach,
                       std::vector<std::string> where) {
    return measured(
        std::move(code), value, limit, measure_sense::at_least, unit, breach, std::move(where));
}

build_health graded(std::vector<build_measure> measures) {
    build_health health{.measures = std::move(measures)};
    for (const auto& measure : health.measures)
        health.grade = std::max(health.grade, measure.grade);
    return health;
}

constexpr std::string_view butterfly_kind = "butterfly";
constexpr std::string_view calendar_kind = "calendar";

std::vector<std::string> expiries_of_kind(std::span<const messaging::fx_vol_violation> violations,
                                          std::string_view kind) {
    std::vector<std::string> expiries;
    for (const auto& violation : violations)
        if (violation.kind == kind)
            expiries.push_back(violation.expiry);
    return expiries;
}

/**
 * The violations of a kind this unit does not name. They are graded as the named
 * kinds are, so a kind the calibration adds later is never read as no violation.
 */
std::vector<std::string>
expiries_of_other_kinds(std::span<const messaging::fx_vol_violation> violations) {
    std::vector<std::string> expiries;
    for (const auto& violation : violations)
        if (violation.kind != butterfly_kind && violation.kind != calendar_kind)
            expiries.push_back(violation.kind + " " + violation.expiry);
    return expiries;
}

std::string cell_named(const std::string& expiry, const std::string& term) {
    return expiry + " x " + term;
}

}

std::string_view to_string(health_grade grade) {
    switch (grade) {
        case health_grade::green:
            return "green";
        case health_grade::amber:
            return "amber";
        case health_grade::red:
            return "red";
    }
    // A value outside the enumeration is read as the worst grade, never as a pass.
    return "red";
}

build_health fx_vol_surface_health(bool converged,
                                   double max_abs_error,
                                   double tolerance,
                                   std::span<const messaging::fx_vol_pillar_fit> pillars,
                                   std::span<const messaging::fx_vol_violation> violations,
                                   std::span<const messaging::fx_vol_missing_pillar> missing) {
    std::vector<std::string> beyond;
    for (const auto& pillar : pillars)
        if (pillar.beyond_tolerance)
            beyond.push_back(pillar.point);

    std::vector<std::string> unquoted;
    for (const auto& pillar : missing)
        unquoted.push_back(pillar.point);

    auto butterflies = expiries_of_kind(violations, butterfly_kind);
    auto calendars = expiries_of_kind(violations, calendar_kind);
    auto others = expiries_of_other_kinds(violations);
    const auto quoted = static_cast<double>(pillars.size());
    const auto asked = quoted + static_cast<double>(missing.size());

    std::vector<build_measure> measures;
    measures.push_back(at_least(
        "search_converged", converged ? 1.0 : 0.0, 1.0, "search", health_grade::amber, {}));
    measures.push_back(at_most(
        "fit_error_worst", max_abs_error, tolerance, volatility_unit, health_grade::amber, beyond));
    measures.push_back(at_least("pillars_within_tolerance",
                                quoted - static_cast<double>(beyond.size()),
                                quoted,
                                "pillars",
                                health_grade::amber,
                                beyond));
    measures.push_back(at_most("butterfly_arbitrage",
                               static_cast<double>(butterflies.size()),
                               0.0,
                               "violations",
                               health_grade::red,
                               butterflies));
    measures.push_back(at_most("calendar_arbitrage",
                               static_cast<double>(calendars.size()),
                               0.0,
                               "violations",
                               health_grade::red,
                               calendars));
    measures.push_back(at_most("other_arbitrage",
                               static_cast<double>(others.size()),
                               0.0,
                               "violations",
                               health_grade::red,
                               others));
    measures.push_back(
        at_least("pillars_quoted", quoted, asked, "pillars", health_grade::amber, unquoted));
    return graded(std::move(measures));
}

build_health ir_vol_surface_health(double max_cell_error,
                                   double tolerance,
                                   std::span<const messaging::ir_vol_cell_fit> cells,
                                   std::span<const messaging::ir_vol_violation> violations,
                                   std::span<const messaging::ir_vol_missing_cell> missing) {
    std::vector<std::string> beyond;
    for (const auto& cell : cells)
        if (cell.beyond_tolerance)
            beyond.push_back(cell_named(cell.expiry, cell.term));

    std::vector<std::string> broken;
    for (const auto& violation : violations)
        broken.push_back(cell_named(violation.expiry, violation.term));

    std::vector<std::string> incomplete;
    for (const auto& cell : missing)
        incomplete.push_back(cell_named(cell.expiry, cell.term));

    const auto fitted = static_cast<double>(cells.size());

    std::vector<build_measure> measures;
    measures.push_back(at_most("fit_error_worst",
                               max_cell_error,
                               tolerance,
                               volatility_unit,
                               health_grade::amber,
                               beyond));
    measures.push_back(at_least("cells_within_tolerance",
                                fitted - static_cast<double>(beyond.size()),
                                fitted,
                                "cells",
                                health_grade::amber,
                                beyond));
    measures.push_back(at_most("arbitrage",
                               static_cast<double>(broken.size()),
                               0.0,
                               "violations",
                               health_grade::red,
                               broken));
    measures.push_back(at_most("cells_incomplete",
                               static_cast<double>(incomplete.size()),
                               0.0,
                               "cells",
                               health_grade::amber,
                               incomplete));
    return graded(std::move(measures));
}

}
