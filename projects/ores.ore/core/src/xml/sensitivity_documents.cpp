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
#include "ores.ore.core/xml/sensitivity_documents.hpp"
#include "ores.ore.core/domain/todays_market_projection.hpp"
#include <algorithm>
#include <array>
#include <format>
#include <ranges>
#include <set>
#include <stdexcept>
#include <vector>

namespace ores::ore::xml {

namespace {

namespace tm = generated::todays_market;

/*
 * How one family is shifted: the shift and the grid it is applied on. The
 * simulation market declares the same grid, so every bucket the sensitivity
 * document shifts lies on a pillar of the market it is applied to.
 */
struct shift_grid {
    std::string_view shift_type;
    std::string_view shift_size;
    std::string_view expiries;
    std::string_view terms;
    std::string_view strikes;
};

constexpr std::string_view yield_tenors = "1M,3M,6M,1Y,2Y,3Y,5Y,7Y,10Y,15Y,20Y,30Y";

constexpr shift_grid curve_grid{"Absolute", "0.0001", yield_tenors, {}, {}};
constexpr shift_grid fx_spot_grid{"Relative", "0.01", {}, {}, {}};
constexpr shift_grid fx_volatility_grid{"Relative", "0.01", "1M,3M,6M,1Y,2Y", {}, {}};
constexpr shift_grid swaption_grid{
    "Absolute", "0.0001", "1M,3M,6M,1Y,2Y,5Y,10Y", "1Y,2Y,5Y,10Y,30Y", {}};
constexpr shift_grid cap_floor_grid{
    "Absolute", "0.0001", "1Y,2Y,3Y,5Y,10Y", {}, "0.01,0.02,0.03,0.04,0.05"};

std::string escaped(std::string_view text) {
    std::string out;
    out.reserve(text.size());
    for (const char c : text) {
        switch (c) {
            case '&':
                out += "&amp;";
                break;
            case '<':
                out += "&lt;";
                break;
            case '>':
                out += "&gt;";
                break;
            case '"':
                out += "&quot;";
                break;
            default:
                out += c;
        }
    }
    return out;
}

void element(std::string& out, int depth, std::string_view name, std::string_view text) {
    out += std::format("{}<{}>{}</{}>\n",
                       std::string(static_cast<std::size_t>(depth) * 2, ' '),
                       name,
                       escaped(text),
                       name);
}

void open(std::string& out, int depth, std::string_view name, std::string_view attributes = {}) {
    out += std::format(
        "{}<{}{}>\n", std::string(static_cast<std::size_t>(depth) * 2, ' '), name, attributes);
}

void close(std::string& out, int depth, std::string_view name) {
    out += std::format("{}</{}>\n", std::string(static_cast<std::size_t>(depth) * 2, ' '), name);
}

// The collection of one kind a configuration names, or none when it names none.
template <typename Collection>
const Collection* named(const std::vector<Collection>& collections, const std::string& id) {
    if (id.empty())
        return nullptr;
    const auto it = std::ranges::find_if(collections, [&id](const auto& c) { return c.id == id; });
    return it == collections.end() ? nullptr : &*it;
}

/*
 * The names a portfolio states: every run of letters, digits, hyphens and
 * underscores, and each hyphen-separated part of one, so a currency is found
 * in an index name such as FX-ECB-EUR-USD as well as in a Currency element.
 */
std::set<std::string, std::less<>> names_in(std::string_view portfolio) {
    std::set<std::string, std::less<>> names;
    const auto word = [](char c) {
        return (c >= 'A' && c <= 'Z') || (c >= 'a' && c <= 'z') || (c >= '0' && c <= '9') ||
               c == '-' || c == '_';
    };
    std::size_t i = 0;
    while (i < portfolio.size()) {
        if (!word(portfolio[i])) {
            ++i;
            continue;
        }
        std::size_t j = i;
        while (j < portfolio.size() && word(portfolio[j]))
            ++j;
        const auto token = portfolio.substr(i, j - i);
        names.emplace(token);
        for (std::size_t from = 0; from <= token.size();) {
            const auto to = std::min(token.find('-', from), token.size());
            names.emplace(token.substr(from, to - from));
            from = to + 1;
        }
        i = j;
    }
    return names;
}

// The market objects one configuration of today's market builds.
struct built_market {
    std::vector<std::string> currencies;
    std::vector<std::string> indices;
    std::vector<std::pair<std::string, std::string>> swap_indices;
    std::vector<std::string> fx_volatility_pairs;
    std::vector<std::string> swaption_keys;
    std::vector<std::string> cap_floor_keys;
};

built_market read_built(const tm::todaysmarket& doc, std::string_view configuration) {
    const auto config = std::ranges::find_if(
        doc.configuration, [configuration](const auto& c) { return c.id == configuration; });
    if (config == doc.configuration.end())
        throw std::invalid_argument(
            std::format("today's market has no configuration '{}' for the sensitivity analytic",
                        configuration));
    built_market built;
    if (const auto* c = named(doc.discounting_curves, config->discounting_curves_id))
        for (const auto& e : c->discounting_curve)
            built.currencies.push_back(e.currency);
    if (const auto* c = named(doc.index_forwarding_curves, config->index_forwarding_curves_id))
        for (const auto& e : c->index)
            built.indices.push_back(e.name);
    if (const auto* c = named(doc.swap_index_curves, config->swap_index_curves_id))
        for (const auto& e : c->swap_index)
            built.swap_indices.emplace_back(e.name, e.discounting);
    if (const auto* c = named(doc.fx_volatilities, config->fx_volatilities_id))
        for (const auto& e : c->fx_volatility)
            built.fx_volatility_pairs.push_back(e.pair);
    if (const auto* c = named(doc.swaption_volatilities, config->swaption_volatilities_id))
        for (const auto& e : c->swaption_volatility)
            built.swaption_keys.push_back(e.key);
    if (const auto* c = named(doc.cap_floor_volatilities, config->cap_floor_volatilities_id))
        for (const auto& e : c->cap_floor_volatility)
            built.cap_floor_keys.push_back(e.key);
    return built;
}

std::string write_simulation(const built_market& built, std::string_view base) {
    std::string out = "<?xml version=\"1.0\" encoding=\"UTF-8\"?>\n";
    open(out, 0, "Simulation");
    open(out, 1, "Market");
    element(out, 2, "BaseCurrency", base);
    open(out, 2, "Currencies");
    element(out, 3, "Currency", base);
    for (const auto& c : built.currencies)
        if (c != base)
            element(out, 3, "Currency", c);
    close(out, 2, "Currencies");
    open(out, 2, "YieldCurves");
    open(out, 3, "Configuration");
    element(out, 4, "Tenors", yield_tenors);
    element(out, 4, "Interpolation", "LogLinear");
    element(out, 4, "Extrapolation", "Y");
    close(out, 3, "Configuration");
    close(out, 2, "YieldCurves");
    open(out, 2, "Indices");
    for (const auto& i : built.indices)
        element(out, 3, "Index", i);
    close(out, 2, "Indices");
    open(out, 2, "SwapIndices");
    for (const auto& [name, discounting] : built.swap_indices) {
        open(out, 3, "SwapIndex");
        element(out, 4, "Name", name);
        element(out, 4, "DiscountingIndex", discounting);
        close(out, 3, "SwapIndex");
    }
    close(out, 2, "SwapIndices");
    open(out, 2, "SwaptionVolatilities");
    element(out, 3, "Simulate", "true");
    element(out, 3, "ReactionToTimeDecay", "ForwardVariance");
    open(out, 3, "Keys");
    for (const auto& k : built.swaption_keys)
        element(out, 4, "Key", k);
    close(out, 3, "Keys");
    element(out, 3, "Expiries", swaption_grid.expiries);
    element(out, 3, "Terms", swaption_grid.terms);
    close(out, 2, "SwaptionVolatilities");
    open(out, 2, "CapFloorVolatilities");
    element(out, 3, "Simulate", "true");
    element(out, 3, "ReactionToTimeDecay", "ForwardVariance");
    open(out, 3, "Keys");
    for (const auto& k : built.cap_floor_keys)
        element(out, 4, "Key", k);
    close(out, 3, "Keys");
    element(out, 3, "Expiries", cap_floor_grid.expiries);
    element(out, 3, "Strikes", cap_floor_grid.strikes);
    close(out, 2, "CapFloorVolatilities");
    open(out, 2, "FxVolatilities");
    element(out, 3, "Simulate", "true");
    element(out, 3, "ReactionToTimeDecay", "ForwardVariance");
    open(out, 3, "CurrencyPairs");
    for (const auto& p : built.fx_volatility_pairs)
        element(out, 4, "CurrencyPair", p);
    close(out, 3, "CurrencyPairs");
    element(out, 3, "Expiries", fx_volatility_grid.expiries);
    element(out, 3, "SimulateATMOnly", "true");
    close(out, 2, "FxVolatilities");
    close(out, 1, "Market");
    close(out, 0, "Simulation");
    return out;
}

void open_shift(std::string& out,
                std::string_view name,
                std::string_view attributes,
                const shift_grid& grid) {
    open(out, 2, name, attributes);
    element(out, 3, "ShiftType", grid.shift_type);
    element(out, 3, "ShiftSize", grid.shift_size);
    element(out, 3, "ShiftScheme", "Forward");
}

std::string attribute(std::string_view name, std::string_view value) {
    return std::format(" {}=\"{}\"", name, escaped(value));
}

std::string write_sensitivity(const built_market& built,
                              const std::set<std::string, std::less<>>& named,
                              std::string_view base,
                              const sensitivity_targets& targets) {
    const auto shifts = [&targets](factor_family f) {
        return targets.families.contains(f);
    };
    const auto on_book = [&named](const std::string& name) {
        return named.contains(name);
    };
    std::string out = "<?xml version=\"1.0\" encoding=\"UTF-8\"?>\n";
    open(out, 0, "SensitivityAnalysis");
    open(out, 1, "DiscountCurves");
    if (shifts(factor_family::discount_curve))
        for (const auto& c : built.currencies | std::views::filter(on_book)) {
            open_shift(out, "DiscountCurve", attribute("ccy", c), curve_grid);
            element(out, 3, "ShiftTenors", curve_grid.expiries);
            close(out, 2, "DiscountCurve");
        }
    close(out, 1, "DiscountCurves");
    open(out, 1, "IndexCurves");
    if (shifts(factor_family::index_curve))
        for (const auto& i : built.indices | std::views::filter(on_book)) {
            open_shift(out, "IndexCurve", attribute("index", i), curve_grid);
            element(out, 3, "ShiftTenors", curve_grid.expiries);
            close(out, 2, "IndexCurve");
        }
    close(out, 1, "IndexCurves");
    open(out, 1, "FxSpots");
    if (shifts(factor_family::fx_spot))
        for (const auto& c : built.currencies | std::views::filter(on_book))
            if (c != base) {
                open_shift(
                    out, "FxSpot", attribute("ccypair", c + std::string(base)), fx_spot_grid);
                close(out, 2, "FxSpot");
            }
    close(out, 1, "FxSpots");
    open(out, 1, "FxVolatilities");
    if (shifts(factor_family::fx_volatility))
        for (const auto& p : built.fx_volatility_pairs) {
            open_shift(out, "FxVolatility", attribute("ccypair", p), fx_volatility_grid);
            element(out, 3, "ShiftExpiries", fx_volatility_grid.expiries);
            element(out, 3, "ShiftStrikes", "");
            close(out, 2, "FxVolatility");
        }
    close(out, 1, "FxVolatilities");
    open(out, 1, "SwaptionVolatilities");
    if (shifts(factor_family::swaption_volatility))
        for (const auto& k : built.swaption_keys) {
            open_shift(out, "SwaptionVolatility", attribute("key", k), swaption_grid);
            element(out, 3, "ShiftExpiries", swaption_grid.expiries);
            element(out, 3, "ShiftStrikes", "");
            element(out, 3, "ShiftTerms", swaption_grid.terms);
            close(out, 2, "SwaptionVolatility");
        }
    close(out, 1, "SwaptionVolatilities");
    open(out, 1, "CapFloorVolatilities");
    if (shifts(factor_family::cap_floor_volatility))
        for (const auto& k : built.cap_floor_keys) {
            open_shift(out, "CapFloorVolatility", attribute("key", k), cap_floor_grid);
            element(out, 3, "ShiftExpiries", cap_floor_grid.expiries);
            element(out, 3, "ShiftStrikes", cap_floor_grid.strikes);
            element(out, 3, "Index", k);
            close(out, 2, "CapFloorVolatility");
        }
    close(out, 1, "CapFloorVolatilities");
    element(out, 1, "ComputeGamma", targets.gamma ? "true" : "false");
    element(out, 1, "UseSpreadedTermStructures", "false");
    close(out, 0, "SensitivityAnalysis");
    return out;
}

}

sensitivity_targets parse_sensitivity_targets(std::string_view text) {
    static constexpr std::array<std::pair<std::string_view, factor_family>, 6> sections{{
        {"DiscountCurves", factor_family::discount_curve},
        {"IndexCurves", factor_family::index_curve},
        {"FxSpots", factor_family::fx_spot},
        {"FxVolatilities", factor_family::fx_volatility},
        {"SwaptionVolatilities", factor_family::swaption_volatility},
        {"CapFloorVolatilities", factor_family::cap_floor_volatility},
    }};
    sensitivity_targets targets;
    for (const auto part : text | std::views::split(',')) {
        std::string_view word(part.begin(), part.end());
        while (!word.empty() && word.front() == ' ')
            word.remove_prefix(1);
        while (!word.empty() && word.back() == ' ')
            word.remove_suffix(1);
        if (word.empty())
            continue;
        if (word == "Gamma") {
            targets.gamma = true;
            continue;
        }
        const auto found =
            std::ranges::find(sections, word, &decltype(sections)::value_type::first);
        if (found == sections.end())
            throw std::invalid_argument(std::format(
                "'{}' is not a sensitivity target; the targets are DiscountCurves, IndexCurves, "
                "FxSpots, FxVolatilities, SwaptionVolatilities, CapFloorVolatilities and Gamma",
                word));
        targets.families.insert(found->second);
    }
    return targets;
}

sensitivity_documents write_sensitivity_documents(std::string_view todays_market,
                                                  std::string_view portfolio,
                                                  std::string_view configuration,
                                                  std::string_view base_currency,
                                                  const sensitivity_targets& targets) {
    if (base_currency.empty())
        throw std::invalid_argument(
            "the run states no base currency, so no FX spot can be quoted against it.");
    const auto doc = domain::todays_market_projection::read(todays_market, "todaysmarket.xml");
    const auto built = read_built(doc, configuration);
    return {.sensitivity = write_sensitivity(built, names_in(portfolio), base_currency, targets),
            .simulation = write_simulation(built, base_currency)};
}

}
