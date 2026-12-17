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
#ifndef ORES_ORE_CORE_XML_FORWARDING_CURVES_HPP
#define ORES_ORE_CORE_XML_FORWARDING_CURVES_HPP

#include "ores.analytics.api/messaging/configuration_document_protocol.hpp"
#include "ores.ore.core/export.hpp"
#include "ores.ore.core/xml/run_package.hpp"
#include <string>
#include <string_view>
#include <unordered_map>
#include <vector>

/**
 * @file forwarding_curves.hpp
 * @brief The curves a run's market data publishes, named in its configuration.
 *
 * A party publishes the curves it bootstraps as discount factors, one
 * DISCOUNT/RATE/CCY/NAME/TERM quote for each pillar, and the run's market data
 * carries them. The party's today's market names the published curves it
 * forwards an index onto or reads as a yield curve, and its curve configuration
 * builds only the curves it bootstraps, so this builds each named published
 * curve directly from its discount factors. It also forwards each term rate the
 * portfolio names, such as GBP-SONIA-3M, on the curve of its overnight index,
 * and discounts each currency the portfolio holds on the curve the party
 * publishes for that currency's overnight index.
 */
namespace ores::ore::xml {

/**
 * @brief A curve the market data publishes as discount factors.
 */
struct published_curve {
    /** The curve's currency, as the quotes state it. */
    std::string currency;
    /** The curve's name, which is the ORE index it projects. */
    std::string name;
    /** The quote keys of its pillars, in key order. */
    std::vector<std::string> quotes;
};

/**
 * @brief The curves a market data file publishes, in name order.
 */
ORES_ORE_CORE_EXPORT std::vector<published_curve> published_curves(std::string_view market_data);

/**
 * @brief An object a run's market configuration names, and what the
 * configuration lacks for ORE to build it.
 */
struct configuration_gap {
    /**
     * @brief The object, such as =CapFloorVolatility USD-LIBOR-6M=.
     */
    std::string object;

    /**
     * @brief What the configuration lacks, such as the forwarding entry of
     * =USD-LIBOR-6M=.
     */
    std::string missing;

    bool operator==(const configuration_gap&) const = default;
};

/**
 * @brief The gaps in the default configuration of a run's today's market.
 *
 * ORE builds only the objects an analytic asks for, so a gap one run never
 * meets fails another that holds other trades or builds the whole market. The
 * default configuration is closed when each cap surface keyed by an index
 * finds that index's forwarding entry, and each =Yield/CCY/ID= curve an index
 * forwarding, yield curve or discounting entry targets is a yield curve of the
 * curve configuration. A cap surface keyed by its currency names no index and
 * is not checked. A package without a today's market or a curve configuration
 * has no configuration to check and reports no gap.
 */
ORES_ORE_CORE_EXPORT std::vector<configuration_gap> configuration_gaps(const input_files& files);

/**
 * @brief The input files, with each published curve the today's market
 * forwards an index onto or names as a yield curve built in the curve
 * configuration, and each term rate the portfolio names forwarded on its
 * overnight index's curve.
 *
 * A curve the today's market targets, from its index forwarding or its yield
 * curves collection, is built when the curve configuration holds no curve of
 * that id and the conventions hold a tenor-based zero convention to read its
 * pillars with. A published curve the today's market does not name is left
 * out, whatever the portfolio names: the stored configuration states what a
 * run needs. A term rate is added only when the today's market forwards its
 * index, the conventions state that index as overnight, and the today's market
 * does not forward the term rate itself. Every other file is returned
 * unchanged.
 */
ORES_ORE_CORE_EXPORT input_files name_forwarding_curves(const input_files& files,
                                                        std::string_view market_data,
                                                        std::string_view portfolio);

/**
 * @brief The input files, with each currency the portfolio holds and the
 * today's market does not discount discounted on the party's published curve
 * of that currency's overnight index.
 *
 * A currency is one a leg, or the bought or sold side of an FX trade, states.
 * Its curve is the published curve of that currency whose name is an overnight
 * index of the conventions, the first in name order when there are several. A
 * currency is left alone when the market already discounts it, when the party
 * publishes no such curve, or when the conventions hold no tenor-based zero
 * convention to read its pillars with; the engine then names the missing
 * discount curve. Every other file is returned unchanged.
 */
ORES_ORE_CORE_EXPORT input_files name_discounting_curves(const input_files& files,
                                                         std::string_view market_data,
                                                         std::string_view portfolio);

/**
 * @brief The ORE name of each curve series a today's market names, by the
 * series' URI.
 *
 * An index forwarding entry whose target is a curve of the curve
 * configuration names that curve's zero series, given in @p zero_series by
 * the curve's target, after the index. Any other index forwarding or yield
 * curve entry, whose target =Yield/CCY/NAME= is a curve the party publishes,
 * names the published discount series of NAME after its key: an index name,
 * or the yield curve's name, which ORE resolves as a reference curve. Where an
 * index forwarding and a yield curve entry name the same series, the index
 * name wins, so the result does not depend on the order of the entries.
 */
ORES_ORE_CORE_EXPORT std::unordered_map<std::string, std::string>
curve_names_of(const ores::analytics::messaging::todays_market_document& market,
               const std::unordered_map<std::string, std::string>& zero_series);

}

#endif
