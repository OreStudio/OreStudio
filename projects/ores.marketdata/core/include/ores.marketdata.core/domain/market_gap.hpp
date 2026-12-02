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
#ifndef ORES_MARKETDATA_CORE_DOMAIN_MARKET_GAP_HPP
#define ORES_MARKETDATA_CORE_DOMAIN_MARKET_GAP_HPP

#include "ores.marketdata.core/export.hpp"
#include <cstdint>
#include <optional>
#include <string_view>

namespace ores::marketdata::domain {

/**
 * @brief Why the market does not answer one requirement.
 *
 * They are different purchases, so a reader that acts on the answer can tell
 * which one it is buying. The vocabulary grows when a read can establish more;
 * a cause no read can state is not invented.
 */
enum class gap_cause : std::uint8_t {
    /// The market answers the address, so nothing is missing.
    answered,
    /// Nothing holds it: no series of the party's, and no fixing of the system tenant's.
    no_series,
    /// A series holds it and carries no point at or before the as-of.
    no_point,
    /// The latest point is older than the age a run accepts, so the value is stale.
    stale
};

/**
 * @brief The text a record writes for @p c.
 *
 * Answered is the empty text, which is the spelling every record already holds
 * and the one a reader of the table compares against.
 */
[[nodiscard]] ORES_MARKETDATA_CORE_EXPORT std::string_view to_string(gap_cause c);

/**
 * @brief The cause @p text names, the empty text being answered.
 *
 * Nothing when the vocabulary does not admit the text: a reader that met an
 * unknown cause would otherwise count it as answered, which is the reading this
 * vocabulary exists to stop.
 */
[[nodiscard]] ORES_MARKETDATA_CORE_EXPORT std::optional<gap_cause>
cause_named(std::string_view text);

/**
 * @brief What an oresmd address names, as far as the address itself says.
 *
 * The kind decides which purchase settles a gap, because a curve is built, a
 * source is subscribed and an instrument's own data is completed in three
 * different places. It is read from the address and from no store, so a caller
 * can classify a requirement before anything holds it.
 */
enum class address_kind : std::uint8_t {
    /// A series a curve or surface produces, which names the curve or surface it belongs to.
    derived_series,
    /// A series an outside source observes, which names no curve.
    observed_series,
    /// One quote, at the series it belongs to.
    quote,
    /// A fixing of a rate the market publishes, such as an IBOR or a CMS rate.
    published_fixing,
    /// A fixing of a reference instrument's own data, such as a bond's.
    reference_fixing,
    /// An address the oresmd grammar refuses, so what it names cannot be said.
    unreadable
};

/// What @p oresmd_uri names.
[[nodiscard]] ORES_MARKETDATA_CORE_EXPORT address_kind kind_of(std::string_view oresmd_uri);

/**
 * @brief What would settle a gap.
 *
 * A remedy names an action and, with the address, the place it is done: the
 * curve or surface the address belongs to, the source that carries it, the
 * instrument whose reference data is short, or the series that needs a point.
 * It is data rather than prose so that the places stay countable and two
 * readers of one gap cannot disagree about what to do.
 */
enum class gap_remedy : std::uint8_t {
    /// Nothing: the market answers the address.
    none,
    /// Build and publish the curve or surface the address belongs to.
    build_curve,
    /// Subscribe the party to the source that carries what the address names.
    subscribe_publisher,
    /// Complete the reference data of the instrument the address names.
    fix_reference_data,
    /// Write a point at or before the as-of.
    extend_series
};

/// The text a record writes for @p r.
[[nodiscard]] ORES_MARKETDATA_CORE_EXPORT std::string_view to_string(gap_remedy r);

/**
 * @brief The remedy a gap implies.
 *
 * A missing point or an old one is an extension of a series whatever the
 * address names, because the series is there and the date is not. A missing
 * series is settled by making the thing that publishes it, which is where what
 * the address names decides: a curve is built, an observed series or a
 * published rate is subscribed, and a reference instrument's own data is
 * completed.
 *
 * =relax_tolerance= is a fourth answer to a stale point that this does not
 * state: accepting an old point is a decision a person takes, not the action a
 * server recommends. An address the grammar refuses implies no remedy, because
 * the read that would name one cannot.
 */
[[nodiscard]] ORES_MARKETDATA_CORE_EXPORT gap_remedy remedy_of(std::string_view oresmd_uri,
                                                               gap_cause cause);

}

#endif
