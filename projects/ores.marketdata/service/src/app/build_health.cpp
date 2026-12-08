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
#include <chrono>
#include <cmath>
#include <limits>
#include <optional>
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

constexpr std::string_view rate_unit = "rate";

/**
 * The size of a number a build states. A number that is not finite is no
 * measurement, and is read as beyond every limit.
 */
double size_of(double value) {
    return std::isfinite(value) ? std::abs(value) : std::numeric_limits<double>::infinity();
}
constexpr std::string_view pillar_unit = "pillars";

/**
 * How a curve lacks information: it is flat, or its zero rates lie on the line
 * through its end pillars, in time or in the order of the pillars. A flat curve
 * is also straight, and is named once.
 */
std::vector<std::string> shapes_without_information(std::span<const curve_pillar> quoted,
                                                    double same_rate) {
    if (quoted.size() < 3)
        return {};
    const auto& first = quoted.front();
    const auto& last = quoted.back();
    bool flat = true;
    bool straight_in_time = last.year_fraction > first.year_fraction;
    bool straight_in_order = true;
    for (std::size_t i = 0; i < quoted.size(); ++i) {
        const auto& pillar = quoted[i];
        if (std::abs(pillar.zero_rate - first.zero_rate) > same_rate)
            flat = false;
        const double rise = last.zero_rate - first.zero_rate;
        if (straight_in_time) {
            const double along = (pillar.year_fraction - first.year_fraction) /
                                 (last.year_fraction - first.year_fraction);
            if (std::abs(pillar.zero_rate - (first.zero_rate + rise * along)) > same_rate)
                straight_in_time = false;
        }
        const double step = static_cast<double>(i) / static_cast<double>(quoted.size() - 1);
        if (std::abs(pillar.zero_rate - (first.zero_rate + rise * step)) > same_rate)
            straight_in_order = false;
    }
    if (flat)
        return {"flat"};
    std::vector<std::string> shapes;
    if (straight_in_time)
        shapes.emplace_back("straight in time");
    if (straight_in_order)
        shapes.emplace_back("straight in pillar order");
    return shapes;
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

build_health spot_health(std::span<const spot_tick> newest_first,
                         std::chrono::system_clock::time_point now,
                         const spot_health_limits& limits) {
    std::vector<build_measure> measures;
    measures.push_back(at_least("spot_observed",
                                newest_first.empty() ? 0.0 : 1.0,
                                1.0,
                                "observations",
                                health_grade::red,
                                {}));
    if (newest_first.empty())
        return graded(std::move(measures));

    const auto& latest = newest_first.front();
    const bool positive = std::isfinite(latest.value) && latest.value > 0.0;
    measures.push_back(
        at_least("spot_positive", positive ? 1.0 : 0.0, 1.0, "observations", health_grade::red, {}));

    const std::chrono::duration<double, std::ratio<3600>> age = now - latest.at;
    measures.push_back(
        at_most("spot_age_hours", age.count(), limits.age_hours, "hours", health_grade::amber, {}));

    const auto read = newest_first.first(std::min(newest_first.size(), limits.motion_window));
    if (read.size() >= limits.motion_fewest) {
        double moves = 0.0;
        for (std::size_t i = 1; i < read.size(); ++i)
            if (read[i].value != read[i - 1].value)
                moves += 1.0;
        measures.push_back(at_least("spot_moves", moves, 1.0, "moves", health_grade::amber, {}));
    }

    std::vector<double> values;
    for (const auto& tick : newest_first)
        if (std::isfinite(tick.value) && tick.value > 0.0)
            values.push_back(tick.value);
    if (values.size() >= 3) {
        auto sorted = values;
        std::ranges::sort(sorted);
        const auto middle = sorted.size() / 2;
        const double median =
            sorted.size() % 2 == 1 ? sorted[middle] : (sorted[middle - 1] + sorted[middle]) / 2.0;
        double worst = 0.0;
        for (std::size_t i = 0; i < std::min(values.size(), limits.jump_window); ++i)
            worst = std::max(worst, std::abs(values[i] / median - 1.0));
        measures.push_back(
            at_most("spot_jump_worst", worst, limits.jump, "fraction", health_grade::amber, {}));
    }
    return graded(std::move(measures));
}

build_health curve_health(std::span<const curve_pillar> pillars,
                          const curve_health_limits& limits) {
    std::vector<curve_pillar> quoted;
    std::vector<std::string> unquoted;
    for (const auto& pillar : pillars) {
        if (pillar.quoted)
            quoted.push_back(pillar);
        else
            unquoted.push_back(pillar.tenor);
    }

    std::vector<build_measure> measures;

    double worst_error = 0.0;
    bool any_error = false;
    std::vector<std::string> not_repriced;
    for (const auto& pillar : quoted) {
        if (!pillar.repricing_error)
            continue;
        any_error = true;
        const double error = size_of(*pillar.repricing_error);
        worst_error = std::max(worst_error, error);
        if (error > limits.repricing_tolerance)
            not_repriced.push_back(pillar.tenor);
    }
    if (any_error)
        measures.push_back(at_most("repricing_error_worst",
                                   worst_error,
                                   limits.repricing_tolerance,
                                   rate_unit,
                                   health_grade::amber,
                                   std::move(not_repriced)));

    std::vector<std::string> below_floor;
    std::vector<std::string> not_positive;
    for (const auto& pillar : quoted) {
        if (!(pillar.forward_rate >= limits.forward_floor) || !std::isfinite(pillar.forward_rate))
            below_floor.push_back(pillar.tenor);
        if (!(pillar.discount_factor > 0.0) || !std::isfinite(pillar.discount_factor))
            not_positive.push_back(pillar.tenor);
    }
    measures.push_back(at_most("forward_floor",
                               static_cast<double>(below_floor.size()),
                               0.0,
                               pillar_unit,
                               health_grade::red,
                               below_floor));
    measures.push_back(at_most("discount_factor_positive",
                               static_cast<double>(not_positive.size()),
                               0.0,
                               pillar_unit,
                               health_grade::red,
                               not_positive));

    if (quoted.size() >= 2) {
        double worst_jump = 0.0;
        std::vector<std::string> jumps;
        for (std::size_t i = 1; i < quoted.size(); ++i) {
            if (quoted[i].expected_jump)
                continue;
            const double jump = size_of(quoted[i].forward_rate - quoted[i - 1].forward_rate);
            worst_jump = std::max(worst_jump, jump);
            if (jump > limits.forward_jump)
                jumps.push_back(quoted[i].tenor);
        }
        measures.push_back(at_most("forward_jump_worst",
                                   worst_jump,
                                   limits.forward_jump,
                                   rate_unit,
                                   health_grade::amber,
                                   std::move(jumps)));
    }

    if (quoted.size() >= 3) {
        auto shapes = shapes_without_information(quoted, limits.same_rate);
        measures.push_back(at_most("shapes_without_information",
                                   static_cast<double>(shapes.size()),
                                   0.0,
                                   "shapes",
                                   health_grade::amber,
                                   shapes));
    }

    measures.push_back(at_least("pillars_quoted",
                                static_cast<double>(quoted.size()),
                                std::max(1.0, static_cast<double>(pillars.size())),
                                pillar_unit,
                                quoted.empty() ? health_grade::red : health_grade::amber,
                                std::move(unquoted)));

    std::optional<double> oldest;
    std::optional<double> newest;
    std::vector<std::string> old_inputs;
    std::vector<std::string> later_inputs;
    for (const auto& pillar : quoted) {
        if (!pillar.input_age_hours)
            continue;
        if (*pillar.input_age_hours < 0.0)
            later_inputs.push_back(pillar.tenor);
        oldest = std::max(oldest.value_or(*pillar.input_age_hours), *pillar.input_age_hours);
        newest = std::min(newest.value_or(*pillar.input_age_hours), *pillar.input_age_hours);
        if (*pillar.input_age_hours > limits.input_age_hours)
            old_inputs.push_back(pillar.tenor);
    }
    if (oldest) {
        measures.push_back(at_most("input_age_oldest",
                                   *oldest,
                                   limits.input_age_hours,
                                   "hours",
                                   health_grade::amber,
                                   old_inputs));
        measures.push_back(at_most("inputs_after_the_as_of",
                                   static_cast<double>(later_inputs.size()),
                                   0.0,
                                   pillar_unit,
                                   health_grade::amber,
                                   later_inputs));
        measures.push_back(at_most("input_age_newest",
                                   *newest,
                                   limits.input_age_hours,
                                   "hours",
                                   health_grade::amber,
                                   std::move(old_inputs)));
    }

    double worst_move = 0.0;
    bool any_move = false;
    bool any_prior = false;
    std::vector<std::string> wild;
    std::vector<std::string> unmoved;
    for (const auto& pillar : quoted) {
        if (!pillar.prior_zero_rate)
            continue;
        any_prior = true;
        const double move = size_of(pillar.zero_rate - *pillar.prior_zero_rate);
        if (move <= limits.same_rate)
            unmoved.push_back(pillar.tenor);
        if (!pillar.daily_volatility || !(*pillar.daily_volatility > 0.0))
            continue;
        any_move = true;
        const double sigmas = move / *pillar.daily_volatility;
        worst_move = std::max(worst_move, sigmas);
        if (sigmas > limits.move_sigmas)
            wild.push_back(pillar.tenor);
    }
    if (any_move)
        measures.push_back(at_most("move_worst",
                                   worst_move,
                                   limits.move_sigmas,
                                   "standard deviations",
                                   health_grade::amber,
                                   std::move(wild)));
    if (any_prior)
        measures.push_back(at_most("pillars_unmoved",
                                   static_cast<double>(unmoved.size()),
                                   0.0,
                                   pillar_unit,
                                   health_grade::amber,
                                   unmoved));

    return graded(std::move(measures));
}

std::vector<curve_pillar>
curve_pillars_of(const messaging::get_curve_analytics_response& analytics) {
    std::vector<curve_pillar> pillars;
    pillars.reserve(analytics.bootstrapped.size());
    for (const auto& point : analytics.bootstrapped) {
        curve_pillar pillar{.tenor = point.tenor,
                            .year_fraction = point.year_fraction,
                            .discount_factor = point.discount_factor,
                            .zero_rate = point.zero_rate,
                            .forward_rate = point.implied_forward,
                            .prior_zero_rate = point.prior_zero_rate};
        const auto market = std::ranges::find(
            analytics.market_pillars, point.tenor, &messaging::curve_market_pillar::tenor);
        if (market != analytics.market_pillars.end()) {
            const std::chrono::duration<double, std::ratio<3600>> age =
                analytics.as_of - market->as_of;
            pillar.input_age_hours = age.count();
        }
        pillars.push_back(std::move(pillar));
    }
    return pillars;
}

std::vector<curve_pillar>
curve_pillars_of(std::span<const ores::analytics::quant::service::bootstrapped_point> points,
                 const std::unordered_map<std::string, std::chrono::system_clock::time_point>&
                     observed_at_by_point_id,
                 ores::analytics::quant::service::day_count_convention_code day_count,
                 std::chrono::year_month_day start,
                 std::chrono::system_clock::time_point as_of) {
    std::vector<curve_pillar> pillars;
    pillars.reserve(points.size());
    std::optional<double> previous_zero;
    std::optional<double> previous_tau;
    for (const auto& point : points) {
        const auto tau = ores::analytics::quant::service::day_count_calculator::year_fraction(
            start, point.date, day_count);
        curve_pillar pillar{.tenor = point.point_id,
                            .year_fraction = tau,
                            .discount_factor = point.discount_factor};
        if (point.discount_factor > 0.0 && tau > 0.0) {
            const auto zero = -std::log(point.discount_factor) / tau;
            pillar.zero_rate = zero;
            pillar.forward_rate =
                previous_zero && previous_tau && tau != *previous_tau ?
                    (*previous_zero * *previous_tau - zero * tau) / (*previous_tau - tau) :
                    zero;
            previous_zero = zero;
            previous_tau = tau;
        }
        const auto observed = observed_at_by_point_id.find(point.point_id);
        if (observed != observed_at_by_point_id.end()) {
            const std::chrono::duration<double, std::ratio<3600>> age = as_of - observed->second;
            pillar.input_age_hours = age.count();
        }
        pillars.push_back(std::move(pillar));
    }
    return pillars;
}

}
