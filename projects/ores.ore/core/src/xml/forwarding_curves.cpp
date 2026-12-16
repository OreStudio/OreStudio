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
#include "ores.ore.core/xml/forwarding_curves.hpp"
#include "ores.marketdata.api/datum/curve_series.hpp"
#include "ores.ore.core/domain/curve_configuration_projection.hpp"
#include "ores.ore.core/domain/run_document_projection.hpp"
#include "ores.ore.core/domain/todays_market_projection.hpp"
#include <boost/uuid/uuid_io.hpp>
#include <algorithm>
#include <cctype>
#include <format>
#include <map>
#include <set>
#include <sstream>

namespace ores::ore::xml {

namespace {

constexpr std::string_view discount_prefix = "DISCOUNT/RATE/";

/**
 * @brief The file a Setup parameter of the run document names, empty when none.
 */
std::string named_file(const input_files& files, std::string_view parameter) {
    const auto run = files.find(std::string(run_document_file));
    if (run == files.end())
        return {};
    const auto setup = domain::run_document_projection::map_setup(
        domain::run_document_projection::read(run->second, std::string(run_document_file)));
    const auto file = std::ranges::find_if(
        setup.files, [parameter](const auto& f) { return f.parameter == parameter; });
    return file == setup.files.end() ? std::string{} : file->name;
}

/**
 * @brief The zero convention a curve of a currency reads its tenor pillars
 * with: the currency's own, or the generic one, or none.
 */
std::string zero_convention(std::string_view conventions, std::string_view currency) {
    for (const auto& id : {std::format("{}-ZERO-TENOR-BASED", currency),
                           std::string("CCY-ZERO-CONVENTIONS-TENOR-BASED")})
        if (conventions.find(std::format("<Id>{}</Id>", id)) != std::string_view::npos)
            return id;
    return {};
}

/**
 * @brief Whether a character ends an index name.
 */
bool bounded(char c) {
    return !(std::isalnum(static_cast<unsigned char>(c)) || c == '-' || c == '_');
}

/**
 * @brief The term rates of an overnight index the portfolio names, such as
 * GBP-SONIA-3M for GBP-SONIA: the index, a dash and a tenor of digits and one
 * of D, W, M or Y.
 */
std::set<std::string> term_rates(std::string_view portfolio, std::string_view index) {
    std::set<std::string> out;
    const auto prefix = std::format("{}-", index);
    for (auto at = portfolio.find(prefix); at != std::string_view::npos;
         at = portfolio.find(prefix, at + 1)) {
        if (at > 0 && !bounded(portfolio[at - 1]))
            continue;
        auto end = at + prefix.size();
        const auto digits = end;
        while (end < portfolio.size() && std::isdigit(static_cast<unsigned char>(portfolio[end])))
            ++end;
        if (end == digits || end == portfolio.size() ||
            std::string_view("DWMY").find(portfolio[end]) == std::string_view::npos)
            continue;
        ++end;
        if (end == portfolio.size() || bounded(portfolio[end]))
            out.insert(std::string(portfolio.substr(at, end - at)));
    }
    return out;
}

/**
 * @brief The curve a published curve is built as.
 *
 * The pillars are discount factors, so the curve interpolates log-linearly in
 * the discount factor, which keeps forward rates flat between pillars. The day
 * counter only turns a pillar date into a time, and the pillars are what the
 * party published, so the curve reproduces them whatever counter it names.
 */
std::string yield_curve_xml(const published_curve& c, std::string_view convention) {
    std::string quotes;
    for (const auto& q : c.quotes)
        quotes += std::format("<Quote>{}</Quote>", q);
    return std::format(
        "<YieldCurve><CurveId>{0}</CurveId>"
        "<CurveDescription>{0} from the discount factors the party publishes</CurveDescription>"
        "<Currency>{1}</Currency><DiscountCurve/>"
        "<Segments><Direct><Type>Discount</Type><Quotes>{2}</Quotes>"
        "<Conventions>{3}</Conventions></Direct></Segments>"
        "<InterpolationVariable>Discount</InterpolationVariable>"
        "<InterpolationMethod>LogLinear</InterpolationMethod>"
        "<YieldCurveDayCounter>A365</YieldCurveDayCounter><Tolerance>1e-12</Tolerance>"
        "</YieldCurve>",
        c.name,
        c.currency,
        quotes,
        convention);
}

/**
 * @brief The text between every open and close tag of a name, in order.
 *
 * A plain text scan: a tag that carries attributes, or a value padded with
 * whitespace, is not matched. The portfolios the platform writes hold neither.
 */
std::vector<std::string_view> tagged(std::string_view xml, std::string_view tag) {
    const auto open = std::format("<{}>", tag);
    const auto close = std::format("</{}>", tag);
    std::vector<std::string_view> out;
    for (auto at = xml.find(open); at != std::string_view::npos; at = xml.find(open, at + 1)) {
        const auto start = at + open.size();
        const auto end = xml.find(close, start);
        if (end == std::string_view::npos)
            break;
        out.push_back(xml.substr(start, end - start));
    }
    return out;
}

/**
 * @brief The currencies the portfolio's legs and FX trades state.
 */
std::set<std::string> held_currencies(std::string_view portfolio) {
    std::set<std::string> out;
    for (const auto tag : {"Currency", "BoughtCurrency", "SoldCurrency"})
        for (const auto value : tagged(portfolio, tag))
            if (value.size() == 3)
                out.insert(std::string(value));
    return out;
}

/**
 * @brief The ids of the overnight index conventions.
 */
std::set<std::string> overnight_indices(std::string_view conventions) {
    std::set<std::string> out;
    for (const auto body : tagged(conventions, "OvernightIndex"))
        for (const auto id : tagged(body, "Id"))
            out.insert(std::string(id));
    return out;
}

/**
 * @brief The curve id a today's market target names, such as GBP-LIBOR-3M for
 * Yield/GBP/GBP-LIBOR-3M: the text after its last slash.
 */
std::string curve_id_of(std::string_view target) {
    const auto slash = target.rfind('/');
    return std::string(slash == std::string_view::npos ? target : target.substr(slash + 1));
}

/**
 * @brief The curve configuration with the yield curves of a fragment added.
 */
std::string with_yield_curves(domain::curve_configuration_projection::document curves,
                              const std::string& yield_curves) {
    const auto added = domain::curve_configuration_projection::read(std::format(
        "<CurveConfiguration><YieldCurves>{}</YieldCurves></CurveConfiguration>", yield_curves));
    std::ranges::copy(added.yield_curves.yield_curve,
                      std::back_inserter(curves.yield_curves.yield_curve));
    curves.present |= added.present;
    curves.yield_curves.present |= added.yield_curves.present;
    return domain::curve_configuration_projection::write(curves);
}

}

std::vector<published_curve> published_curves(std::string_view market_data) {
    std::map<std::string, published_curve> by_name;
    std::istringstream in{std::string(market_data)};
    std::string line;
    while (std::getline(in, line)) {
        std::istringstream fields{line};
        std::string date, key;
        if (!(fields >> date >> key) || date.starts_with('#') || !key.starts_with(discount_prefix))
            continue;
        const auto rest = std::string_view(key).substr(discount_prefix.size());
        const auto first = rest.find('/');
        const auto second = rest.find('/', first + 1);
        if (first == std::string_view::npos || second == std::string_view::npos ||
            rest.find('/', second + 1) != std::string_view::npos)
            continue;
        const auto name = std::string(rest.substr(first + 1, second - first - 1));
        auto& curve = by_name[name];
        curve.currency = std::string(rest.substr(0, first));
        curve.name = name;
        curve.quotes.push_back(key);
    }
    std::vector<published_curve> out;
    for (auto& [_, c] : by_name) {
        std::ranges::sort(c.quotes);
        c.quotes.erase(std::ranges::unique(c.quotes).begin(), c.quotes.end());
        out.push_back(std::move(c));
    }
    return out;
}

std::vector<configuration_gap> configuration_gaps(const input_files& files) {
    const auto market_file = named_file(files, "marketConfigFile");
    const auto curve_file = named_file(files, "curveConfigFile");
    const auto market_it = files.find(market_file);
    const auto curve_it = files.find(curve_file);
    if (market_it == files.end() || curve_it == files.end())
        return {};

    const auto market = domain::todays_market_projection::read(market_it->second, market_file);
    const auto curves = domain::curve_configuration_projection::read(curve_it->second, curve_file);
    std::set<std::string> built;
    for (const auto& y : curves.yield_curves.yield_curve)
        built.insert(y.curve_id);

    using config = generated::todays_market::configuration_type;
    const auto configured = [&](std::string config::* member) {
        for (const auto& c : market.configuration)
            if (c.id == "default" && !(c.*member).empty())
                return c.*member;
        return std::string("default");
    };
    const auto collection = [](const auto& collections, const std::string& id) {
        const auto it =
            std::ranges::find_if(collections, [&](const auto& c) { return c.id == id; });
        return it == collections.end() ? nullptr : &*it;
    };

    std::vector<configuration_gap> out;
    const auto check_curve = [&](std::string object, std::string_view target) {
        if (!target.starts_with("Yield/"))
            return;
        const auto id = curve_id_of(target);
        if (!built.contains(id))
            out.push_back({std::move(object), std::format("the yield curve {}", id)});
    };

    std::set<std::string> forwarded;
    if (const auto* c = collection(market.index_forwarding_curves,
                                   configured(&config::index_forwarding_curves_id)))
        for (const auto& i : c->index) {
            forwarded.insert(i.name);
            check_curve(std::format("Index {}", i.name), i.value);
        }
    if (const auto* c = collection(market.yield_curves, configured(&config::yield_curves_id)))
        for (const auto& y : c->yield_curve)
            check_curve(std::format("YieldCurve {}", y.name), y.value);
    if (const auto* c =
            collection(market.discounting_curves, configured(&config::discounting_curves_id)))
        for (const auto& d : c->discounting_curve)
            check_curve(std::format("DiscountingCurve {}", d.currency), d.value);
    if (const auto* c = collection(market.cap_floor_volatilities,
                                   configured(&config::cap_floor_volatilities_id)))
        for (const auto& v : c->cap_floor_volatility)
            if (!v.key.empty() && !forwarded.contains(v.key))
                out.push_back({std::format("CapFloorVolatility {}", v.key),
                               std::format("the forwarding entry of {}", v.key)});
    return out;
}

input_files name_forwarding_curves(const input_files& files,
                                   std::string_view market_data,
                                   std::string_view portfolio) {
    const auto market_file = named_file(files, "marketConfigFile");
    const auto curve_file = named_file(files, "curveConfigFile");
    const auto conventions_file = named_file(files, "conventionsFile");
    const auto market_it = files.find(market_file);
    const auto curve_it = files.find(curve_file);
    const auto conventions_it = files.find(conventions_file);
    if (market_it == files.end() || curve_it == files.end() || conventions_it == files.end())
        return files;

    auto market = domain::todays_market_projection::read(market_it->second, market_file);
    auto curves = domain::curve_configuration_projection::read(curve_it->second, curve_file);

    std::set<std::string> forwarded;
    for (const auto& collection : market.index_forwarding_curves)
        for (const auto& i : collection.index)
            forwarded.insert(i.name);
    std::set<std::string> built;
    for (const auto& y : curves.yield_curves.yield_curve)
        built.insert(y.curve_id);

    std::string forwarding_id = "default";
    std::string yield_curves_id = "default";
    for (const auto& c : market.configuration)
        if (c.id == "default") {
            if (!c.index_forwarding_curves_id.empty())
                forwarding_id = c.index_forwarding_curves_id;
            if (!c.yield_curves_id.empty())
                yield_curves_id = c.yield_curves_id;
        }
    const auto collection = std::ranges::find_if(
        market.index_forwarding_curves, [&](const auto& c) { return c.id == forwarding_id; });
    if (collection == market.index_forwarding_curves.end())
        return files;

    std::string yield_curves;
    std::string indices;
    std::vector<std::pair<std::string, std::string>> sources;
    std::set<std::string> targeted;
    for (const auto& i : collection->index) {
        sources.emplace_back(i.name, i.value);
        targeted.insert(curve_id_of(i.value));
    }
    for (const auto& c : market.yield_curves)
        if (c.id == yield_curves_id)
            for (const auto& y : c.yield_curve)
                targeted.insert(curve_id_of(y.value));
    for (const auto& c : published_curves(market_data)) {
        if (built.contains(c.name) || !targeted.contains(c.name))
            continue;
        const auto convention = zero_convention(conventions_it->second, c.currency);
        if (convention.empty())
            continue;
        yield_curves += yield_curve_xml(c, convention);
    }
    // A term rate is projected off its overnight index's curve, so a term rate
    // the portfolio names is forwarded on the curve its overnight index uses.
    const auto overnight = overnight_indices(conventions_it->second);
    for (const auto& [name, target] : sources)
        if (overnight.contains(name))
            for (const auto& term : term_rates(portfolio, name))
                if (!forwarded.contains(term))
                    indices += std::format("<Index name=\"{}\">{}</Index>", term, target);
    if (indices.empty() && yield_curves.empty())
        return files;

    auto out = files;
    if (!yield_curves.empty())
        out[curve_file] = with_yield_curves(std::move(curves), yield_curves);
    if (indices.empty())
        return out;

    const auto added_indices = domain::todays_market_projection::read(std::format(
        "<TodaysMarket><IndexForwardingCurves id=\"{}\">{}</IndexForwardingCurves></TodaysMarket>",
        forwarding_id,
        indices));
    const auto& added_collection = added_indices.index_forwarding_curves.front();
    std::ranges::copy(added_collection.index, std::back_inserter(collection->index));
    collection->present |= added_collection.present;

    out[market_file] = domain::todays_market_projection::write(market);
    return out;
}

std::unordered_map<std::string, std::string>
curve_names_of(const ores::analytics::messaging::todays_market_document& market,
               const std::unordered_map<std::string, std::string>& zero_series) {
    std::set<std::string> forwarding;
    std::set<std::string> yield;
    for (const auto& c : market.collections) {
        if (c.collection == "IndexForwardingCurves")
            forwarding.insert(boost::uuids::to_string(c.id));
        else if (c.collection == "YieldCurves")
            yield.insert(boost::uuids::to_string(c.id));
    }

    std::unordered_map<std::string, std::string> out;
    for (const auto& e : market.entries) {
        if (!e.key_value || e.key_value->empty())
            continue;
        const auto collection = boost::uuids::to_string(e.todays_market_collection_id);
        const auto forwards = forwarding.contains(collection);
        if (!forwards && !yield.contains(collection))
            continue;
        if (const auto zero = zero_series.find(e.target); zero != zero_series.end()) {
            if (forwards)
                out[zero->second] = *e.key_value;
            continue;
        }
        const std::string_view target = e.target;
        constexpr std::string_view section = "Yield/";
        if (!target.starts_with(section))
            continue;
        const auto slash = target.find('/', section.size());
        if (slash == std::string_view::npos)
            continue;
        const auto uri = ores::marketdata::datum::curve_series_uri(
            target.substr(section.size(), slash - section.size()),
            ores::marketdata::datum::instrument_type::discount,
            target.substr(slash + 1));
        if (!uri)
            continue;
        if (forwards)
            out[*uri] = *e.key_value;
        else
            out.try_emplace(*uri, *e.key_value);
    }
    return out;
}

input_files name_discounting_curves(const input_files& files,
                                    std::string_view market_data,
                                    std::string_view portfolio) {
    const auto market_file = named_file(files, "marketConfigFile");
    const auto curve_file = named_file(files, "curveConfigFile");
    const auto conventions_file = named_file(files, "conventionsFile");
    const auto market_it = files.find(market_file);
    const auto curve_it = files.find(curve_file);
    const auto conventions_it = files.find(conventions_file);
    if (market_it == files.end() || curve_it == files.end() || conventions_it == files.end())
        return files;

    auto market = domain::todays_market_projection::read(market_it->second, market_file);
    std::string discounting_id = "default";
    for (const auto& c : market.configuration)
        if (c.id == "default" && !c.discounting_curves_id.empty())
            discounting_id = c.discounting_curves_id;
    const auto collection = std::ranges::find_if(
        market.discounting_curves, [&](const auto& c) { return c.id == discounting_id; });
    if (collection == market.discounting_curves.end())
        return files;

    std::set<std::string> discounted;
    for (const auto& d : collection->discounting_curve)
        discounted.insert(d.currency);
    auto curves = domain::curve_configuration_projection::read(curve_it->second, curve_file);
    std::set<std::string> built;
    for (const auto& y : curves.yield_curves.yield_curve)
        built.insert(y.curve_id);

    const auto overnight = overnight_indices(conventions_it->second);
    const auto published = published_curves(market_data);
    std::string yield_curves;
    std::string discounts;
    for (const auto& currency : held_currencies(portfolio)) {
        if (discounted.contains(currency))
            continue;
        const auto curve = std::ranges::find_if(published, [&](const auto& c) {
            return c.currency == currency && overnight.contains(c.name);
        });
        if (curve == published.end())
            continue;
        const auto convention = zero_convention(conventions_it->second, currency);
        if (convention.empty())
            continue;
        if (!built.contains(curve->name)) {
            yield_curves += yield_curve_xml(*curve, convention);
            built.insert(curve->name);
        }
        discounts += std::format("<DiscountingCurve currency=\"{}\">Yield/{}/{}</DiscountingCurve>",
                                 currency,
                                 currency,
                                 curve->name);
    }
    if (discounts.empty())
        return files;

    auto out = files;
    if (!yield_curves.empty())
        out[curve_file] = with_yield_curves(std::move(curves), yield_curves);

    const auto added = domain::todays_market_projection::read(std::format(
        "<TodaysMarket><DiscountingCurves id=\"{}\">{}</DiscountingCurves></TodaysMarket>",
        discounting_id,
        discounts));
    const auto& added_collection = added.discounting_curves.front();
    std::ranges::copy(added_collection.discounting_curve,
                      std::back_inserter(collection->discounting_curve));
    collection->present |= added_collection.present;

    out[market_file] = domain::todays_market_projection::write(market);
    return out;
}

}
