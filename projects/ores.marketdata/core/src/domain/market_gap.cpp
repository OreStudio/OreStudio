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
#include "ores.marketdata.core/domain/market_gap.hpp"
#include "ores.marketdata.api/datum/market_datum.hpp"
#include "ores.marketdata.api/datum/market_index.hpp"
#include "ores.marketdata.api/datum/oresmd_uri_codec.hpp"

namespace ores::marketdata::domain {

std::string_view to_string(gap_cause c) {
    switch (c) {
        case gap_cause::answered:
            return {};
        case gap_cause::no_series:
            return "no_series";
        case gap_cause::no_point:
            return "no_point";
        case gap_cause::stale:
            return "stale";
    }
    return {};
}

std::optional<gap_cause> cause_named(std::string_view text) {
    if (text.empty())
        return gap_cause::answered;
    if (text == "no_series")
        return gap_cause::no_series;
    if (text == "no_point")
        return gap_cause::no_point;
    if (text == "stale")
        return gap_cause::stale;
    return std::nullopt;
}

address_kind kind_of(std::string_view oresmd_uri) {
    // A fixing is read first: its grammar is the narrow one, and a fixing URI
    // that names a bond cannot also be a series of one.
    if (const auto index = datum::oresmd_uri_codec::read_index(oresmd_uri)) {
        switch (index->family()) {
            case datum::index_family::bond:
            case datum::index_family::bond_future:
                return address_kind::reference_fixing;
            default:
                return address_kind::published_fixing;
        }
    }
    if (const auto one = datum::oresmd_uri_codec::read(oresmd_uri)) {
        if (!one->is_series())
            return address_kind::quote;
        // What a curve or surface publishes names the curve or surface it was
        // built from; what an outside source observes names only its subject.
        if (one->holds(datum::field::curve_id) || one->holds(datum::field::surface_id))
            return address_kind::derived_series;
        return address_kind::observed_series;
    }
    return address_kind::unreadable;
}

std::string_view to_string(gap_remedy r) {
    switch (r) {
        case gap_remedy::none:
            return "none";
        case gap_remedy::build_curve:
            return "build_curve";
        case gap_remedy::subscribe_publisher:
            return "subscribe_publisher";
        case gap_remedy::fix_reference_data:
            return "fix_reference_data";
        case gap_remedy::extend_series:
            return "extend_series";
    }
    return "none";
}

gap_remedy remedy_of(std::string_view oresmd_uri, gap_cause cause) {
    switch (cause) {
        case gap_cause::answered:
            return gap_remedy::none;
        case gap_cause::no_point:
        case gap_cause::stale:
            return gap_remedy::extend_series;
        case gap_cause::no_series:
            break;
    }
    switch (kind_of(oresmd_uri)) {
        case address_kind::derived_series:
            return gap_remedy::build_curve;
        case address_kind::observed_series:
        case address_kind::quote:
        case address_kind::published_fixing:
            return gap_remedy::subscribe_publisher;
        case address_kind::reference_fixing:
            return gap_remedy::fix_reference_data;
        case address_kind::unreadable:
            return gap_remedy::none;
    }
    return gap_remedy::none;
}

}
