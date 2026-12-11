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
#include "ores.marketdata.core/vendor/ice_notation.hpp"
#include "notation_support.hpp"
#include "ores.marketdata.api/datum/market_index.hpp"
#include "ores.marketdata.api/datum/oresmd_uri_codec.hpp"
#include <algorithm>
#include <cctype>
#include <optional>
#include <string>
#include <utility>

namespace ores::marketdata::vendor {

namespace {

namespace datum = ores::marketdata::datum;

constexpr std::string_view ice_notation_scheme = "ice_ticker";
constexpr std::string_view ice_notation_field = "BID";
/// A swap rate fixing is a setting, not a side of a book: it carries the value.
constexpr std::string_view ice_swap_rate_field = "value";
/// The name ICE's ids give the swap rate it administers, between the currency and the term.
constexpr std::string_view ice_swap_rate_name = "ISR";

/// The term of an ICE swap rate id, CCY.ISR.<n>Y, or nothing for an id of another shape.
std::optional<std::pair<std::string, std::string>> swap_rate_of(const std::string& id) {
    const auto first = id.find('.');
    if (first != 3)
        return std::nullopt;
    const auto second = id.find('.', first + 1);
    if (second == std::string::npos ||
        id.substr(first + 1, second - first - 1) != ice_swap_rate_name)
        return std::nullopt;
    const std::string term = id.substr(second + 1);
    if (term.size() < 2 || term.back() != 'Y' ||
        !std::ranges::all_of(term.substr(0, term.size() - 1),
                             [](unsigned char c) { return std::isdigit(c) != 0; }))
        return std::nullopt;
    return std::pair{id.substr(0, first), term};
}

}

std::string_view ice_notation::provider() const {
    return "ice";
}

std::string_view ice_notation::id_scheme() const {
    return ice_notation_scheme;
}

price_side ice_notation::primary_side() const {
    return price_side::bid;
}

bool ice_notation::names_index_tenor() const {
    return true;
}

std::expected<quote_description, notation_error>
ice_notation::read(const messaging::vendor_id& id) const {
    using detail::fail;
    if (id.id_scheme != ice_notation_scheme)
        return fail(notation_error::kind::wrong_scheme,
                    "ICE ids use the scheme ice_ticker, not '" + id.id_scheme + "'.");

    if (const auto swap = swap_rate_of(id.external_id)) {
        if (id.field != ice_swap_rate_field)
            return fail(notation_error::kind::wrong_field,
                        "An ICE swap rate carries its value: '" + id.field + "'.");
        if (!detail::is_currency_code(swap->first))
            return fail(notation_error::kind::malformed,
                        "'" + id.external_id + "' names no currency.");
        const auto index = datum::market_index::make(
            datum::index_family::swap, swap->first, {{"tenor", swap->second}});
        if (!index)
            return fail(notation_error::kind::malformed,
                        "'" + id.external_id + "' names no swap rate: " + index.error());
        const auto item = datum::oresmd_uri_codec::write_index(*index);
        if (!item)
            return fail(notation_error::kind::not_representable,
                        "'" + id.external_id + "' has no address: " + item.error());
        return quote_description{index_fixing{.item = *item}};
    }

    fx_option_quote option;
    if (detail::parse_dot_option(id.external_id, option)) {
        if (id.field != ice_notation_field)
            return fail(notation_error::kind::wrong_field,
                        "An ICE volatility carries the bid: '" + id.field + "'.");
        if (option.base == option.quote)
            return fail(notation_error::kind::malformed,
                        "A pair holds two different currencies: '" + id.external_id + "'.");
        return quote_description{option};
    }

    swaption_quote swaption;
    if (detail::parse_dot_swaption(id.external_id, swaption)) {
        if (id.field != ice_notation_field)
            return fail(notation_error::kind::wrong_field,
                        "An ICE volatility carries the bid: '" + id.field + "'.");
        return quote_description{swaption};
    }

    cap_floor_quote cap;
    if (detail::parse_dot_cap(id.external_id, cap)) {
        if (id.field != ice_notation_field)
            return fail(notation_error::kind::wrong_field,
                        "An ICE volatility carries the bid: '" + id.field + "'.");
        return quote_description{cap};
    }

    ir_curve_pillar pillar;
    if (!detail::parse_dot_pillar_with_tenor(id.external_id, pillar))
        return fail(notation_error::kind::malformed,
                    "Not an ICE curve pillar or volatility point: '" + id.external_id + "'.");
    if (id.field != ice_notation_field)
        return fail(notation_error::kind::wrong_field,
                    "An ICE curve pillar carries the bid price: '" + id.field + "'.");
    if (pillar.start_tenor == pillar.end_tenor)
        return fail(notation_error::kind::malformed,
                    "A pillar ends after it starts: '" + id.external_id + "'.");
    return quote_description{pillar};
}

std::expected<messaging::vendor_id, notation_error>
ice_notation::write(const quote_description& description) const {
    using detail::fail;
    if (const auto* fixing = std::get_if<index_fixing>(&description)) {
        const auto index =
            detail::canonical_fixing_of(fixing->item, datum::index_family::swap, "a swap rate");
        if (!index)
            return std::unexpected(index.error());
        const auto* tenor = index->get("tenor");
        if (tenor == nullptr || index->get("tag") != nullptr)
            return fail(notation_error::kind::not_representable,
                        "An ICE swap rate names a currency and a term, and no tag.");
        const std::string external =
            index->subject() + "." + std::string(ice_swap_rate_name) + "." + *tenor;
        if (!swap_rate_of(external))
            return fail(notation_error::kind::not_representable,
                        "An ICE swap rate's term is a count of years: '" + *tenor + "'.");
        return messaging::vendor_id{.id_scheme = std::string(ice_notation_scheme),
                                    .external_id = external,
                                    .field = std::string(ice_swap_rate_field)};
    }
    if (const auto* option = std::get_if<fx_option_quote>(&description)) {
        if (const auto ok = detail::check_option(*option); !ok)
            return std::unexpected(ok.error());
        return messaging::vendor_id{.id_scheme = std::string(ice_notation_scheme),
                                    .external_id = detail::write_dot_option(*option),
                                    .field = std::string(ice_notation_field)};
    }
    if (const auto* swaption = std::get_if<swaption_quote>(&description)) {
        if (const auto ok = detail::check_swaption(*swaption); !ok)
            return std::unexpected(ok.error());
        return messaging::vendor_id{.id_scheme = std::string(ice_notation_scheme),
                                    .external_id = detail::write_dot_swaption(*swaption),
                                    .field = std::string(ice_notation_field)};
    }
    if (const auto* cap = std::get_if<cap_floor_quote>(&description)) {
        if (const auto ok = detail::check_cap(*cap); !ok)
            return std::unexpected(ok.error());
        return messaging::vendor_id{.id_scheme = std::string(ice_notation_scheme),
                                    .external_id = detail::write_dot_cap(*cap),
                                    .field = std::string(ice_notation_field)};
    }
    const auto pillar = detail::ir_pillar_of(description);
    if (!pillar)
        return std::unexpected(pillar.error());
    if (const auto ok = detail::check_pillar(*pillar); !ok)
        return std::unexpected(ok.error());
    if (pillar->index_tenor.empty())
        return fail(
            notation_error::kind::not_representable,
            "An ICE id names the tenor of the curve's index, which this quote leaves empty.");
    return messaging::vendor_id{.id_scheme = std::string(ice_notation_scheme),
                                .external_id = detail::write_dot_pillar_with_tenor(*pillar),
                                .field = std::string(ice_notation_field)};
}

}
