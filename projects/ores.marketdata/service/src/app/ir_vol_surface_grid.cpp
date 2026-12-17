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
#include "ores.marketdata.service/app/ir_vol_surface_grid.hpp"
#include "ores.marketdata.api/datum/market_datum.hpp"
#include "ores.marketdata.api/datum/oresmd_uri_codec.hpp"
#include "ores.marketdata.service/app/ir_vol_surface_calibration_fit.hpp"
#include "ores.platform/numeric/floating_point.hpp"
#include <algorithm>
#include <cmath>
#include <map>
#include <stdexcept>

namespace ores::marketdata::service::app {

namespace datum = ores::marketdata::datum;

namespace {

/// The strike level a published point names: the money for a datum that states no level, the
/// distance otherwise.
std::optional<std::string> published_level_of(const datum::market_datum& quote) {
    if (!quote.holds(datum::field::dimension))
        return std::nullopt;
    const auto* dimension = quote.get<datum::field::dimension>();
    if (!dimension)
        return std::nullopt;
    if (dimension->text() == "ATM")
        return std::string("ATM");
    if (!quote.holds(datum::field::strike_level))
        return std::nullopt;
    const auto* level = quote.get<datum::field::strike_level>();
    if (!level)
        return std::nullopt;
    return level->text();
}

/// The level the blueprint lists a published distance under, so that a series that writes -1 and
/// a grid that lists -1 name one level.
std::optional<std::string> listed_level(const std::string& text,
                                        const std::vector<std::string>& labels) {
    const auto stated = strike_distance(text);
    if (!stated)
        return std::nullopt;
    for (const auto& label : labels) {
        const auto distance = strike_distance(label);
        if (distance && *distance == *stated)
            return label;
    }
    return std::nullopt;
}

}

std::optional<ir_vol_grid_point> grid_point_of(const datum::market_datum& point,
                                               const ir_vol_strike_ladder& levels,
                                               double volatility) {
    if (point.type() == datum::instrument_type::capfloor) {
        const auto* maturity = point.get<datum::field::term>();
        const auto* tenor = point.get<datum::field::index_tenor>();
        const auto* strike = point.get<datum::field::strike_level>();
        const auto rate =
            strike ? ores::platform::numeric::parse_double(strike->text()) : std::nullopt;
        if (!maturity || !tenor || !rate)
            return std::nullopt;
        const auto at = std::ranges::find(levels.distances, *rate);
        if (at == levels.distances.end())
            return std::nullopt;
        return ir_vol_grid_point{
            .expiry = maturity->text(),
            .term = tenor->text(),
            .level = levels.labels[static_cast<std::size_t>(at - levels.distances.begin())],
            .volatility = volatility};
    }
    if (!point.holds(datum::field::expiry) || !point.holds(datum::field::term))
        return std::nullopt;
    const auto* expiry = point.get<datum::field::expiry>();
    const auto* term = point.get<datum::field::term>();
    const auto level = published_level_of(point);
    if (!expiry || !term || !level)
        return std::nullopt;
    const auto listed = listed_level(*level, levels.labels);
    if (!listed)
        return std::nullopt;
    return ir_vol_grid_point{
        .expiry = expiry->text(), .term = term->text(), .level = *listed, .volatility = volatility};
}

std::expected<ir_vol_marked_point, std::string>
marked_point_of(const std::string& address,
                const datum::market_datum& output_series,
                const ir_vol_surface_axes& axes,
                double mark) {
    const auto named = datum::oresmd_uri_codec::read(address);
    if (!named)
        return std::unexpected("The point " + address +
                               " is not an oresmd address: " + named.error() + ".");
    const auto series = datum::oresmd_uri_codec::write(datum::series_of(*named));
    const auto expected_series = datum::oresmd_uri_codec::write(output_series);
    if (!series || !expected_series || *series != *expected_series)
        return std::unexpected("The point " + address +
                               " is not a point of the surface's output series" +
                               (expected_series ? ", " + *expected_series : std::string{}) + ".");
    const auto levels = axes.smile_model == "pass_through" ? cap_strike_ladder_from(axes.levels) :
                                                             strike_ladder_from(axes.levels);
    const auto expiries = tenor_ladder_from(axes.expiries, "expiry");
    const auto terms = tenor_ladder_from(axes.terms, "term");
    if (!levels || !expiries || !terms)
        return std::unexpected(std::string("The blueprint's grid is refused."));
    const auto point = grid_point_of(*named, *levels, mark);
    if (!point || std::ranges::find(expiries->labels, point->expiry) == expiries->labels.end() ||
        std::ranges::find(terms->labels, point->term) == terms->labels.end())
        return std::unexpected("The point " + address + " is not on the blueprint's grid.");
    const auto spelled = datum::oresmd_uri_codec::write(*named);
    if (!spelled)
        return std::unexpected("The point " + address +
                               " has no oresmd address: " + spelled.error() + ".");
    return ir_vol_marked_point{.datum = *named, .address = *spelled, .point = *point};
}

std::expected<ir_vol_pin, std::string>
pin_of(const std::string& target, const ir_vol_surface_axes& axes, double value) {
    std::map<std::string, std::string> fields;
    std::size_t start = 0;
    while (start <= target.size()) {
        const auto end = std::min(target.find('&', start), target.size());
        const auto part = target.substr(start, end - start);
        const auto equals = part.find('=');
        if (equals == std::string::npos ||
            !fields.emplace(part.substr(0, equals), part.substr(equals + 1)).second)
            return std::unexpected("A pin names its cell and parameter as "
                                   "expiry=10Y&term=2Y&parameter=rho, not " +
                                   target + ".");
        start = end + 1;
    }
    if (fields.size() != 3 || !fields.contains("expiry") || !fields.contains("term") ||
        !fields.contains("parameter"))
        return std::unexpected("A pin names its cell and parameter as "
                               "expiry=10Y&term=2Y&parameter=rho, not " +
                               target + ".");
    ir_vol_pin pin{.expiry = fields["expiry"],
                   .term = fields["term"],
                   .parameter = fields["parameter"],
                   .target = "expiry=" + fields["expiry"] + "&term=" + fields["term"] +
                             "&parameter=" + fields["parameter"]};
    if (axes.smile_model != "normal_essvi")
        return std::unexpected(std::string("Only a fitted surface has a smile to pin."));
    const auto expiries = tenor_ladder_from(axes.expiries, "expiry");
    const auto terms = tenor_ladder_from(axes.terms, "term");
    if (!expiries || !terms)
        return std::unexpected(std::string("The blueprint's grid is refused."));
    if (std::ranges::find(expiries->labels, pin.expiry) == expiries->labels.end() ||
        std::ranges::find(terms->labels, pin.term) == terms->labels.end())
        return std::unexpected("The cell " + pin.expiry + " " + pin.term +
                               " is not on the blueprint's grid.");
    if (pin.parameter == "rho") {
        if (!(std::abs(value) <= ores::analytics::quant::service::essvi_rho_bound))
            return std::unexpected(std::string("A pinned rho lies between -0.99 and 0.99."));
    } else if (pin.parameter == "psi") {
        if (!(value > 0.0 && std::isfinite(value)))
            return std::unexpected(std::string("A pinned psi is greater than zero."));
    } else {
        return std::unexpected("A pin keeps rho or psi, not " + pin.parameter + ".");
    }
    return pin;
}

namespace {

std::optional<std::size_t> index_of(const std::vector<std::string>& axis,
                                    const std::string& value) {
    const auto found = std::ranges::find(axis, value);
    if (found == axis.end())
        return std::nullopt;
    return static_cast<std::size_t>(found - axis.begin());
}

}

std::expected<ir_vol_grid, std::string>
ir_vol_surface_grid_of(std::vector<ir_vol_grid_point> points,
                       std::string_view expiries,
                       std::string_view terms,
                       std::string_view levels,
                       const std::string& expiry,
                       const std::string& term,
                       std::string_view smile_model) {
    const auto expiry_axis = tenor_ladder_from(expiries, "expiry");
    if (!expiry_axis)
        return std::unexpected(expiry_axis.error());
    const auto term_axis = tenor_ladder_from(terms, "term");
    if (!term_axis)
        return std::unexpected(term_axis.error());
    const auto level_axis =
        smile_model == "pass_through" ? cap_strike_ladder_from(levels) : strike_ladder_from(levels);
    if (!level_axis)
        return std::unexpected(level_axis.error());

    ir_vol_grid out;
    out.expiries = expiry_axis->labels;
    out.terms = term_axis->labels;
    out.levels = level_axis->labels;

    if (!expiry.empty() && !index_of(out.expiries, expiry))
        return std::unexpected("the surface holds no expiry " + expiry + ".");
    if (!term.empty() && !index_of(out.terms, term))
        return std::unexpected("the surface holds no term " + term + ".");

    struct ordered final {
        std::size_t expiry;
        std::size_t term;
        std::size_t level;
        double volatility;
    };
    std::vector<ordered> kept;
    for (const auto& point : points) {
        const auto e = index_of(out.expiries, point.expiry);
        const auto t = index_of(out.terms, point.term);
        const auto l = index_of(out.levels, point.level);
        if (!e || !t || !l)
            return std::unexpected("the point " + point.expiry + " " + point.term + " " +
                                   point.level + " is not on the blueprint's grid.");
        if (!expiry.empty() && point.expiry != expiry)
            continue;
        if (!term.empty() && point.term != term)
            continue;
        kept.push_back({*e, *t, *l, point.volatility});
    }
    if (kept.empty())
        return std::unexpected("the surface holds no point of the slice asked for.");
    std::ranges::sort(kept, [](const auto& a, const auto& b) {
        if (a.expiry != b.expiry)
            return a.expiry < b.expiry;
        if (a.term != b.term)
            return a.term < b.term;
        return a.level < b.level;
    });

    for (const auto& point : kept)
        out.points.push_back({.expiry = out.expiries[point.expiry],
                              .term = out.terms[point.term],
                              .level = out.levels[point.level],
                              .volatility = point.volatility});

    // The axes are the blueprint's, and a slice names the values it holds: an
    // expiry slice holds every term, and every strike level of each. The
    // points are named from the whole axes first, because an index in a point
    // is a position on the blueprint's grid, not on the narrowed one.
    if (!expiry.empty())
        out.expiries = {expiry};
    if (!term.empty())
        out.terms = {term};
    return out;
}

}
