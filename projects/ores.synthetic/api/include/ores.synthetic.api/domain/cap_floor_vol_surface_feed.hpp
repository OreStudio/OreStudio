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
/**
 * AUTO-GENERATED FILE - DO NOT EDIT MANUALLY
 * Template: cpp_domain_type_class.hpp.mustache
 * To modify, update the template and regenerate.
 */
#ifndef ORES_SYNTHETIC_API_DOMAIN_CAP_FLOOR_VOL_SURFACE_FEED_HPP
#define ORES_SYNTHETIC_API_DOMAIN_CAP_FLOOR_VOL_SURFACE_FEED_HPP

#include "ores.utility/uuid/tenant_id.hpp"
#include <boost/uuid/uuid.hpp>
#include <chrono>
#include <optional>
#include <string>
#include <string_view>

namespace ores::synthetic::domain {

/**
 * @brief A synthetic cap and floor volatility surface for one index: the maturities and strikes it
 * quotes and the swaption state it shares.
 *
 * A synthetic cap and floor volatility surface of one index, such as USD-LIBOR-1M. It has no
 * state of its own: it shares the state of the swaption surface that follows the curve
 * curve_name names, as OD-9 rules, mapping each of that surface's expiries to a caplet's by the
 * curve's law at the caplet's period. Each cap of maturities is a strip of caplets of
 * rate_computation_period on the index, projected and discounted on the curve
 * index_curve_name names, and is quoted at each strike of strikes as one flat normal
 * volatility. The surface is quoted by the vendors whose
 * cap_floor_vol_view rows name it.
 */
struct cap_floor_vol_surface_feed final {
    /**
     * @brief Version number for optimistic locking and change tracking.
     */
    int version = 0;

    /**
     * @brief Tenant identifier for multi-tenancy isolation.
     */
    utility::uuid::tenant_id tenant_id = utility::uuid::tenant_id::system();

    /**
     * @brief Surrogate UUID uniquely identifying this row.
     */
    boost::uuids::uuid id;

    /**
     * @brief Owning party: the system party, which runs the installation's feeds.
     */
    boost::uuids::uuid party_id;

    /**
     * @brief Parent market_data_generation_config this feed belongs to.
     */
    boost::uuids::uuid config_id;

    /**
     * @brief The index the caps' caplets fix on, by its ORE name, such as USD-LIBOR-1M.
     */
    std::string index_name;

    /**
     * @brief The currency of the index, such as USD.
     */
    std::string currency_code;

    /**
     * @brief The source the feed publishes under, which names its subject.
     */
    std::string source_name;

    /**
     * @brief How many surfaces the feed emits an hour.
     */
    int ticks_per_hour = 0;

    /**
     * @brief Whether the feed may be started at all.
     */
    bool enabled = false;

    /**
     * @brief Whether the feed starts on its own when the service starts.
     */
    bool auto_start = false;

    /**
     * @brief The folder the feed lives under, as every feed of a collection does.
     */
    std::optional<boost::uuids::uuid> folder_id;

    /**
     * @brief The asset class the feed belongs to: always interest_rates.
     */
    std::string asset_class_code = "interest_rates";

    /**
     * @brief How the feed's ticks arrive: periodic, poisson or hawkes, as for every feed.
     */
    std::string arrival_mode = "periodic";

    /**
     * @brief For hawkes: the expected number of further ticks per tick, below one.
     */
    double branching_ratio = 0.0;

    /**
     * @brief For hawkes: how fast a burst fades, per second.
     */
    double decay = 1.0;

    /**
     * @brief How strongly a market-wide regime moves this feed, where one is the average.
     */
    double sensitivity = 1.0;

    /**
     * @brief The index's own tenor, such as 1M, and 1D for an overnight index: the tenor its quotes
     * name, as ORE keys a cap quote by its index.
     */
    std::string index_tenor;

    /**
     * @brief The period of each caplet, such as 3M. A LIBOR caplet's period is its index's tenor;
     * an overnight caplet compounds the index's fixings over this period, which ORE reads as the
     * cap surface's rate computation period.
     */
    std::string rate_computation_period;

    /**
     * @brief The cap maturities the surface quotes, comma separated, such as 1Y,2Y,5Y,10Y.
     */
    std::string maturities;

    /**
     * @brief The strikes each maturity is quoted at, comma separated: ATM, the cap's own
     * at-the-money strike, or an absolute rate, such as ATM,0.02,0.04.
     */
    std::string strikes;

    /**
     * @brief The source name of the curve whose short rate and swaption state the caps share: an
     * edge of the feed graph, the curve a swaption surface follows.
     */
    std::string curve_name;

    /**
     * @brief The source name of the index's curve, which projects and discounts each caplet: an
     * edge of the feed graph.
     */
    std::string index_curve_name;

    /**
     * @brief Username of the person who last modified this cap and floor volatility surface feed.
     */
    std::string modified_by;

    /**
     * @brief Username of the account that performed this action.
     */
    std::string performed_by;

    /**
     * @brief Code identifying the reason for the change.
     *
     * References change_reasons table (soft FK).
     */
    std::string change_reason_code;

    /**
     * @brief Free-text commentary explaining the change.
     */
    std::string change_commentary;

    /**
     * @brief Timestamp when this version of the record was recorded.
     *
     * The transaction-time window's start, which the store sets from its own
     * clock. It travels with the audit members because it is only ever read
     * with them: the history builder takes a version type that carries an
     * actor *and* this timestamp, so an entity without the actor has no use
     * for the timestamp either.
     */
    std::chrono::system_clock::time_point recorded_at;

    /**
     * @brief Value equality.
     *
     * Every generated domain type is a value: two of them are equal when their
     * members are, whatever the entity means. A test that round-trips one
     * through the wire asserts exactly that, so equality is part of the shape
     * rather than something each entity decides -- an entity without it cannot
     * be round-trip tested at all, which is why the omission went unnoticed
     * until the diff payloads were the first generated types to have a test.
     */
    friend bool operator==(const cap_floor_vol_surface_feed&,
                           const cap_floor_vol_surface_feed&) = default;
};

/**
 * @brief Dispatch-key identifier for cap_floor_vol_surface_feed, e.g. for the
 * generic history-diff request and action registries. Single source
 * of truth: every call site spells entity_type_of(value) regardless
 * of which entity it holds.
 */
[[nodiscard]] constexpr std::string_view entity_type_of(const cap_floor_vol_surface_feed&) {
    return "ores.synthetic.cap_floor_vol_surface_feed";
}

}

#endif
