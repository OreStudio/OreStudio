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
#include "ores.analytics.quant/service/essvi_surface.hpp"
#include "ores.analytics.quant/service/fx_expiry_dates.hpp"
#include "ores.platform/numeric/floating_point.hpp"
#include <algorithm>
#include <charconv>
#include <cmath>
#include <format>
#include <set>
#include <stdexcept>
#include <utility>

namespace ores::marketdata::service::app {

namespace {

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

std::expected<ir_vol_strike_ladder, std::string> cap_strike_ladder_from(std::string_view text) {
    const auto labels = labels_of(text, "strike");
    if (!labels)
        return std::unexpected(labels.error());
    std::vector<std::pair<double, std::string>> rates;
    for (const auto& label : *labels) {
        const auto rate = ores::platform::numeric::parse_double(label);
        if (!rate || !std::isfinite(*rate))
            return std::unexpected("the strike '" + label + "' is not a rate");
        if (std::ranges::any_of(rates, [&](const auto& r) { return r.first == *rate; }))
            return std::unexpected("the strike '" + label + "' is listed twice");
        rates.emplace_back(*rate, label);
    }
    std::ranges::sort(rates);
    ir_vol_strike_ladder ladder;
    for (const auto& [rate, label] : rates) {
        ladder.labels.push_back(label);
        ladder.distances.push_back(rate);
    }
    return ladder;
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

ir_vol_cell_fit fit_cell(const ir_vol_cell_quotes& quotes,
                         const ir_vol_strike_ladder& ladder,
                         double years,
                         const ores::analytics::quant::service::essvi_slice_pins& pins) {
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

    // A slice has three parameters, so it needs the money and two further levels, one fewer for
    // each pinned parameter; the money also sets how far one standardised distance is, as the
    // vendor's ladder states its strikes.
    const auto money = on_ladder.find(0.0);
    const std::size_t needed = 3 - (pins.rho ? 1U : 0U) - (pins.psi ? 1U : 0U);
    if (money == on_ladder.end() || on_ladder.size() < needed || !(years > 0.0))
        return fit;

    const double money_per_distance = money->second * std::sqrt(years);
    std::vector<ores::analytics::quant::service::essvi_quote> points;
    for (const auto& [distance, volatility] : on_ladder)
        points.push_back({.money = distance * money_per_distance, .volatility = volatility});
    const auto slice = ores::analytics::quant::service::fit_essvi_slice(points, years, pins);
    if (!slice)
        return fit;

    fit.smile = {.slice = slice->slice, .years = years, .money_per_distance = money_per_distance};
    fit.max_error = slice->max_error;
    double worst = -1.0;
    for (const auto& [distance, volatility] : on_ladder) {
        const double error = std::abs(volatility_at(fit.smile, distance) - volatility);
        if (error > worst) {
            worst = error;
            fit.worst_distance = distance;
        }
    }
    fit.fitted = true;
    return fit;
}

double volatility_at(const ir_vol_smile& smile, double distance) {
    if (!(smile.years > 0.0))
        return 0.0;
    const double variance = ores::analytics::quant::service::essvi_total_variance(
        smile.slice, distance * smile.money_per_distance);
    return variance > 0.0 ? std::sqrt(variance / smile.years) : 0.0;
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

std::vector<ir_vol_violation> butterfly_violations(std::string_view term,
                                                   std::span<const ir_vol_fitted_expiry> expiries) {
    std::vector<ir_vol_violation> out;
    for (const auto& e : expiries) {
        const auto& slice = e.smile.slice;
        if (ores::analytics::quant::service::essvi_butterfly_free(slice))
            continue;
        const double wing = 1.0 + std::abs(slice.rho);
        const auto broken =
            slice.psi * wing >= 4.0 ?
                std::format("psi (1 + |rho|) = {:.6g} reaches 4", slice.psi * wing) :
                std::format("psi^2 (1 + |rho|) = {:.6g} exceeds 4 theta = {:.6g}",
                            slice.psi * slice.psi * wing,
                            4.0 * slice.theta);
        out.push_back({.kind = "butterfly",
                       .expiry = e.expiry,
                       .term = std::string(term),
                       .level = {},
                       .description = std::format(
                           "the smile's density is negative: {}, at psi {:.6g} and rho {:.4g}",
                           broken,
                           slice.psi,
                           slice.rho)});
    }
    return out;
}

}
