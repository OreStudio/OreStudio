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
#include "ores.marketdata.service/app/ir_vol_surface_calibration_fit.hpp"
#include "ores.analytics.quant/service/fx_expiry_dates.hpp"
#include <algorithm>
#include <charconv>
#include <cmath>
#include <format>
#include <set>
#include <stdexcept>

namespace ores::marketdata::service::app {

namespace {

/// The tolerance the calendar check compares two total variances with, so that the arithmetic of
/// a square and a multiply is not reported as an arbitrage.
constexpr double calendar_tolerance = 1e-9;

/// A whole distance a wing is stated at, and the one past it that the smile must stay positive at.
constexpr double one_distance = 1.0;

std::expected<std::string_view, std::string> trimmed(std::string_view text) {
    const auto first = text.find_first_not_of(" \t");
    if (first == std::string_view::npos)
        return std::unexpected("an empty label");
    const auto last = text.find_last_not_of(" \t");
    return text.substr(first, last - first + 1);
}

std::expected<std::vector<std::string>, std::string> labels_of(std::string_view text,
                                                               std::string_view what) {
    if (text.empty())
        return std::unexpected("the " + std::string(what) + " list is empty");
    std::vector<std::string> out;
    std::size_t at = 0;
    while (at <= text.size()) {
        const auto comma = text.find(',', at);
        const auto piece =
            text.substr(at, comma == std::string_view::npos ? std::string_view::npos : comma - at);
        const auto label = trimmed(piece);
        if (!label)
            return std::unexpected("the " + std::string(what) + " list '" + std::string(text) +
                                   "' holds an empty label");
        out.emplace_back(*label);
        if (comma == std::string_view::npos)
            break;
        at = comma + 1;
    }
    return out;
}

}

std::expected<double, std::string> strike_distance(std::string_view level) {
    const auto label = trimmed(level);
    if (!label)
        return std::unexpected("a strike level is empty");
    if (*label == "ATM")
        return 0.0;
    const bool signed_plus = label->front() == '+';
    const auto* digits = label->data() + (signed_plus ? 1 : 0);
    int distance = 0;
    const auto [end, ec] = std::from_chars(digits, label->data() + label->size(), distance);
    if (ec != std::errc{} || end != label->data() + label->size())
        return std::unexpected("the strike level '" + std::string(*label) +
                               "' is neither ATM nor a whole standardised distance");
    if (distance == 0)
        return std::unexpected("the strike level '" + std::string(*label) +
                               "' states a distance of zero, and the money is written ATM");
    return static_cast<double>(distance);
}

std::expected<ir_vol_strike_ladder, std::string> strike_ladder_from(std::string_view text) {
    const auto labels = labels_of(text, "strike level");
    if (!labels)
        return std::unexpected(labels.error());
    ir_vol_strike_ladder ladder;
    std::set<double> distances;
    for (const auto& label : *labels) {
        const auto distance = strike_distance(label);
        if (!distance)
            return std::unexpected(distance.error());
        if (!distances.insert(*distance).second)
            return std::unexpected("the strike level '" + label + "' is listed twice");
        ladder.labels.push_back(label);
        ladder.distances.push_back(*distance);
    }
    if (!distances.contains(0.0))
        return std::unexpected("the strike ladder " + std::string(text) +
                               " quotes no level at the money, so no smile has a level to be "
                               "fitted at");
    std::vector<std::size_t> order(ladder.size());
    for (std::size_t i = 0; i < order.size(); ++i)
        order[i] = i;
    std::ranges::sort(order, {}, [&](std::size_t i) { return ladder.distances[i]; });
    ir_vol_strike_ladder sorted;
    for (const auto i : order) {
        sorted.labels.push_back(ladder.labels[i]);
        sorted.distances.push_back(ladder.distances[i]);
    }
    return sorted;
}

std::expected<ir_vol_tenor_ladder, std::string> tenor_ladder_from(std::string_view text,
                                                                  std::string_view what) {
    const auto labels = labels_of(text, what);
    if (!labels)
        return std::unexpected(labels.error());
    ir_vol_tenor_ladder ladder;
    for (const auto& label : *labels) {
        // The surface's time axis is the quoted tenor's own length, as the derived source's
        // producer states it: days over 365, months over 12. The two read one definition, so a
        // producer and a calibration cannot disagree about how long a tenor is.
        const auto years = ores::analytics::quant::service::fx_vol_tenor_years(label);
        if (!years)
            return std::unexpected("the " + std::string(what) + " '" + label +
                                   "' is not a count and a unit, so the surface has no time axis "
                                   "for it");
        if (std::ranges::find(ladder.years, *years) != ladder.years.end())
            return std::unexpected("the " + std::string(what) + " '" + label +
                                   "' names a length another " + std::string(what) +
                                   " of the grid already names");
        ladder.labels.push_back(label);
        ladder.years.push_back(*years);
    }
    std::vector<std::size_t> order(ladder.size());
    for (std::size_t i = 0; i < order.size(); ++i)
        order[i] = i;
    std::ranges::sort(order, {}, [&](std::size_t i) { return ladder.years[i]; });
    ir_vol_tenor_ladder sorted;
    for (const auto i : order) {
        sorted.labels.push_back(ladder.labels[i]);
        sorted.years.push_back(ladder.years[i]);
    }
    return sorted;
}

ir_vol_cell_fit fit_cell(const ir_vol_cell_quotes& quotes, const ir_vol_strike_ladder& ladder) {
    // The grid is the ladder's: a level the cell states beyond it belongs to another surface, and
    // fitting it would bend this one's smile and count a quote the grid does not hold.
    std::map<double, double> on_ladder;
    for (const auto& distance : ladder.distances)
        if (const auto quoted = quotes.by_distance.find(distance);
            quoted != quotes.by_distance.end())
            on_ladder.emplace(quoted->first, quoted->second);

    ir_vol_cell_fit fit;
    for (std::size_t i = 0; i < ladder.size(); ++i)
        if (!on_ladder.contains(ladder.distances[i]))
            fit.missing_levels.push_back(ladder.labels[i]);
    fit.quotes = static_cast<int>(on_ladder.size());

    // A line needs the money it is anchored at and two further levels to say how far its quotes
    // sit from it. A cell quoting less is reported, not fitted to too little.
    if (!on_ladder.contains(0.0) || on_ladder.size() < 3)
        return fit;

    const double n = static_cast<double>(on_ladder.size());
    double sum_x = 0.0;
    double sum_y = 0.0;
    for (const auto& [distance, volatility] : on_ladder) {
        sum_x += distance;
        sum_y += volatility;
    }
    const double mean_x = sum_x / n;
    const double mean_y = sum_y / n;
    double covariance = 0.0;
    double variance = 0.0;
    for (const auto& [distance, volatility] : on_ladder) {
        const double dx = distance - mean_x;
        covariance += dx * (volatility - mean_y);
        variance += dx * dx;
    }
    if (!(variance > 0.0))
        return fit;

    fit.smile.skew = covariance / variance;
    fit.smile.at_money = mean_y - fit.smile.skew * mean_x;
    for (const auto& [distance, volatility] : on_ladder)
        fit.max_error =
            std::max(fit.max_error, std::abs(volatility - volatility_at(fit.smile, distance)));
    fit.fitted = true;
    return fit;
}

double volatility_at(const ir_vol_smile& smile, double distance) {
    return smile.at_money + smile.skew * distance;
}

std::optional<expiry_interpolation_rule> interpolation_rule_named(std::string_view code) {
    if (code == code_of(expiry_interpolation_rule::linear_total_variance))
        return expiry_interpolation_rule::linear_total_variance;
    if (code == code_of(expiry_interpolation_rule::flat_forward_variance))
        return expiry_interpolation_rule::flat_forward_variance;
    return std::nullopt;
}

std::string_view code_of(expiry_interpolation_rule rule) {
    switch (rule) {
        case expiry_interpolation_rule::linear_total_variance:
            return "linear_total_variance";
        case expiry_interpolation_rule::flat_forward_variance:
            return "flat_forward_variance";
    }
    return {};
}

std::optional<double> interpolated_volatility(expiry_interpolation_rule rule,
                                              double years,
                                              double earlier_years,
                                              double earlier_volatility,
                                              double later_years,
                                              double later_volatility) {
    if (!(later_years > earlier_years) || !(years > 0.0))
        return std::nullopt;
    // The ends of an interval are the fitted expiries themselves, and a caller that asks for one
    // gets the fit rather than a rule's arithmetic on it.
    if (years <= earlier_years)
        return earlier_volatility;
    if (years >= later_years)
        return later_volatility;

    switch (rule) {
        case expiry_interpolation_rule::flat_forward_variance:
            return earlier_volatility > 0.0 ? std::optional<double>{earlier_volatility} :
                                              std::nullopt;
        case expiry_interpolation_rule::linear_total_variance:
            break;
    }
    const double earlier_variance = earlier_volatility * earlier_volatility * earlier_years;
    const double later_variance = later_volatility * later_volatility * later_years;
    const double share = (years - earlier_years) / (later_years - earlier_years);
    const double variance = earlier_variance + (later_variance - earlier_variance) * share;
    if (!(variance > 0.0))
        return std::nullopt;
    return std::sqrt(variance / years);
}

std::vector<ir_vol_violation> calendar_violations(std::string_view term,
                                                  std::string_view level,
                                                  std::span<const ir_vol_expiry_point> by_expiry) {
    std::vector<ir_vol_violation> out;
    for (std::size_t i = 1; i < by_expiry.size(); ++i) {
        const auto& earlier = by_expiry[i - 1];
        const auto& later = by_expiry[i];
        const double earlier_variance = earlier.volatility * earlier.volatility * earlier.years;
        const double later_variance = later.volatility * later.volatility * later.years;
        if (later_variance >= earlier_variance * (1.0 - calendar_tolerance))
            continue;
        out.push_back({.kind = "calendar",
                       .expiry = later.expiry,
                       .term = std::string(term),
                       .level = std::string(level),
                       .description = std::format(
                           "total variance falls from {} to {}: {:.6g} at {:.4g}y to {:.6g} at "
                           "{:.4g}y, at strike level {}",
                           earlier.expiry,
                           later.expiry,
                           earlier_variance,
                           earlier.years,
                           later_variance,
                           later.years,
                           level)});
    }
    return out;
}

std::vector<ir_vol_violation> wing_violations(std::string_view expiry,
                                              std::string_view term,
                                              const ir_vol_smile& smile,
                                              const ir_vol_strike_ladder& ladder) {
    std::vector<ir_vol_violation> out;
    if (ladder.size() < 2)
        return out;
    const struct {
        double distance;
        std::string_view level;
    } wings[] = {{ladder.distances.front() - one_distance, ladder.labels.front()},
                 {ladder.distances.back() + one_distance, ladder.labels.back()}};
    for (const auto& wing : wings) {
        const double volatility = volatility_at(smile, wing.distance);
        if (volatility > 0.0)
            continue;
        out.push_back({.kind = "wing",
                       .expiry = std::string(expiry),
                       .term = std::string(term),
                       .level = std::string(wing.level),
                       .description = std::format(
                           "the smile is {:.6g} at a distance of {:g}, one past the wing {}, "
                           "so the surface quotes a volatility no quote supports",
                           volatility,
                           wing.distance,
                           wing.level)});
    }
    return out;
}

}
